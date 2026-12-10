;;;; measurement-tests.lisp
;;;;
;;;; Author: Robert Smith

(in-package #:qvm-tests)

;;; A "cheeky measurement test" is one that subverts the measurement
;;; chain compilation.

(deftest test-index-to-address ()
  "Test the INDEX-TO-ADDRESS function."
  (let ((index        #b1111)
        (test-cases '(#b11110
                      #b11101
                      #b11011
                      #b10111
                      #b01111)))
    (loop :for i :below (length test-cases)
          :for address :in test-cases
          :do (is (= address (qvm::index-to-address index i 0))))))

(deftest test-simple-measurements ()
  "Test that some simple measurements work."
  (with-execution-modes (:compile :interpret)
    (let ((p (with-output-to-quil
               "DECLARE ro BIT[3]"
               "X 0"
               "X 2"
               "MEASURE 0 ro[0]"
               "MEASURE 1 ro[1]"
               "MEASURE 2 ro[2]")))
      (let ((qvm (qvm:run-program (cl-quil:qubits-needed p) p)))
        (is (= 1 (qvm:memory-ref qvm "ro" 0)))
        (is (= 0 (qvm:memory-ref qvm "ro" 1)))
        (is (= 1 (qvm:memory-ref qvm "ro" 2)))))))

(deftest test-simple-cheeky-measurements ()
  "Test that some simple measurements work subverting measurement chain optimization."
  (with-execution-modes (:compile)
    (let ((p (with-output-to-quil
               "DECLARE ro BIT[3]"
               "X 0"
               "X 2"
               "X 3"
               "MEASURE 0 ro[0]"
               "MEASURE 1 ro[1]"
               "MEASURE 2 ro[2]")))
      (let ((qvm (qvm:run-program (cl-quil:qubits-needed p) p)))
        (is (= 1 (qvm:memory-ref qvm "ro" 0)))
        (is (= 0 (qvm:memory-ref qvm "ro" 1)))
        (is (= 1 (qvm:memory-ref qvm "ro" 2)))))))

(deftest test-simple-measurements-with-swap ()
  "Test that some simple measurements work with SWAP."
  (with-execution-modes (:compile :interpret)
    (let ((p (with-output-to-quil
               "DECLARE ro BIT[3]"
               "X 0"
               "X 2"
               "SWAP 0 1"
               "SWAP 0 2"
               "MEASURE 0 ro[0]"
               "MEASURE 1 ro[1]"
               "MEASURE 2 ro[2]")))
      (let ((qvm (qvm:run-program (cl-quil:qubits-needed p) p)))
        (is (= 1 (qvm:memory-ref qvm "ro" 0)))
        (is (= 1 (qvm:memory-ref qvm "ro" 1)))
        (is (= 0 (qvm:memory-ref qvm "ro" 2)))))))

(deftest test-simple-cheeky-measurements-with-swap ()
  "Test that some simple measurements work with SWAP subverting measurement chain optimization."
  (with-execution-modes (:compile)
    (let ((p (with-output-to-quil
               "DECLARE ro BIT[3]"
               "X 0"
               "X 2"
               "X 3"
               "SWAP 0 1"
               "SWAP 0 2"
               "MEASURE 0 ro[0]"
               "MEASURE 1 ro[1]"
               "MEASURE 2 ro[2]")))
      (let ((qvm (qvm:run-program (cl-quil:qubits-needed p) p)))
        (is (= 1 (qvm:memory-ref qvm "ro" 0)))
        (is (= 1 (qvm:memory-ref qvm "ro" 1)))
        (is (= 0 (qvm:memory-ref qvm "ro" 2)))))))

(deftest test-unit-wavefunction-after-measurements ()
  "Test that the wavefunction is of length nearly 1 after measurements."
  (with-execution-modes (:compile :interpret)
    (let ((progs (loop :for i :from 5 :to 15
                       :collect (with-output-to-quil
                                  (loop :for q :below i
                                        :do (format t "H ~D~%MEASURE ~D~%" q q))))))
      (loop :for p :in progs
            :for q := (qvm:run-program (cl-quil:qubits-needed p) p)
            :do (is (double-float= 1 (sqrt (reduce #'+ (qvm::amplitudes q) :key #'probability))))))))

(deftest test-unit-wavefunction-after-cheeky-measurements ()
  "Test that the wavefunction is of length nearly 1 after measurements subverting measurement chain optimization."
  (with-execution-modes (:compile)
    (let ((progs (loop :for i :from 5 :to 15
                       :collect (with-output-to-quil
                                  (format t "X ~D~%" i)
                                  (loop :for q :below i
                                        :do (format t "H ~D~%MEASURE ~D~%" q q))))))
      (loop :for p :in progs
            :for q := (qvm:run-program (cl-quil:qubits-needed p) p)
            :do (is (double-float= 1 (sqrt (reduce #'+ (qvm::amplitudes q) :key #'probability))))))))

(deftest test-measure-chain-compilation-with-jumps ()
  "A chain of measurements is compiled only if programs can't jump into the middle of it."
  (flet ((compiled-code (program)
           (let ((qvm (qvm:make-qvm 2)))
             (qvm:load-program qvm (quil:parse-quil program))
             (qvm::compile-measure-chains (qvm::program qvm) 2))))
    (is (typep (aref (compiled-code "JUMP @m; X 0; LABEL @m; MEASURE 0; MEASURE 1") 2)
               'qvm::measure-all))
    (is (typep (aref (compiled-code "JUMP @m; MEASURE 0; LABEL @m; MEASURE 1") 2)
               'quil:measure-discard)))
  (let ((qvm::*compile-measure-chains* t))
    (with-execution-modes (:compile :interpret)
      (let ((qvm (qvm:run-program 2 (with-output-to-quil
                                      "DECLARE ro BIT[2]"
                                      "X 0"
                                      "X 1"
                                      "JUMP @middle"
                                      "MEASURE 0 ro[0]"
                                      "LABEL @middle"
                                      "MEASURE 1 ro[1]"))))
        (is (= 0 (qvm:memory-ref qvm "ro" 0)))
        (is (= 1 (qvm:memory-ref qvm "ro" 1)))))))

(defun test-range (program repetitions percent-zeros percent-ones &key (tolerance 0.05))
  (let ((q (qvm:make-qvm (cl-quil:qubits-needed program)
                         :classical-memory-model
                         (qvm::memory-descriptors-to-qvm-memory-model
                          (quil:parsed-program-memory-definitions program))))
        (counts (vector 0 0)))
    (qvm:load-program q program)
    (loop :repeat repetitions
          :do (qvm::reset-classical-memory q)
              (qvm::reset-quantum-state q)
              (qvm:run q)
              (incf (aref counts (qvm:memory-ref q "ro" 0))))
    (let ((got-percent-zeros (float (/ (aref counts 0) repetitions)))
          (got-percent-ones  (float (/ (aref counts 1) repetitions))))
      (is (<= (max 0.0 (- percent-zeros tolerance))
              got-percent-zeros
              (min 1.0 (+ percent-zeros tolerance))))
      (is (<= (max 0.0 (- percent-ones tolerance))
              got-percent-ones
              (min 1.0 (+ percent-ones tolerance)))))))

;;; these statistical tests are cheeky

(deftest test-hadamard-measurements ()
  (with-execution-modes (:compile :interpret :no-parallel)
    (let ((n 100000)
          (p (with-output-to-quil
               "DECLARE ro BIT"
               "I 1"
               "H 0"
               "MEASURE 0 ro[0]"
               "RESET")))
      (test-range p n 0.5 0.5))))

(deftest test-quarter-rotation-measurements ()
  (with-execution-modes (:compile :interpret :no-parallel)
    (let* ((n 100000)
           (one (expt (sin (/ pi 4 2)) 2))
           (zero (- 1 one))
           (p (with-output-to-quil
                "DECLARE ro BIT"
                "I 1"
                "RX(pi/4) 0"
                "MEASURE 0 ro[0]"
                "RESET")))
      (test-range p n zero one))))

(deftest test-three-quarter-rotation-measurements ()
  (with-execution-modes (:compile :interpret :no-parallel)
    (let* ((n 100000)
           (zero (expt (sin (/ pi 4 2)) 2))
           (one (- 1 zero))
           (p (with-output-to-quil
                "DECLARE ro BIT"
                "I 1"
                "RX(3*pi/4) 0"
                "MEASURE 0 ro[0]"
                "RESET")))
      (test-range p n zero one))))

(deftest test-eighth-rotation-measurements ()
  (with-execution-modes (:compile :interpret :no-parallel)
    (let* ((n 100000)
           (one (expt (sin (/ pi 8 2)) 2))
           (zero (- 1 one))
           (p (with-output-to-quil
                "DECLARE ro BIT"
                "I 1"
                "RX(pi/8) 0"
                "MEASURE 0 ro[0]"
                "RESET")))
      (test-range p n zero one))))

(deftest test-sample-wavefunction ()
  "Test that we can sample from a wavefunction correctly."
  (flet ((test-vector (&rest args)
           (apply #'make-vector
                  (length args)
                  (mapcar #'sqrt args))))
    ;; Simple uniform test.
    (let ((v (test-vector 0.1 0.1 0.1 0.1 0.1 0.1 0.1 0.1)))
      (loop :for i :below (length v)
            :for p :from 0.0d0 :by 0.1d0
            :do (is (= i (qvm::sample-wavefunction-as-distribution-in-parallel-truly v p))))
      (is (= 1 (qvm::sample-wavefunction-as-distribution-in-parallel-truly v 0.11d0)))
      (is (= 1 (qvm::sample-wavefunction-as-distribution-in-parallel-truly v 0.15d0)))
      (is (= 7 (qvm::sample-wavefunction-as-distribution-in-parallel-truly v 1.0d0))))

    ;; Slightly more complicated test.
    (let ((v (test-vector 0.0 0.0 0.0 0.1 0.5 0.2 0.1 0.1)))
      (is (= 3 (qvm::sample-wavefunction-as-distribution-in-parallel-truly v 0.0d0)))
      (is (= 3 (qvm::sample-wavefunction-as-distribution-in-parallel-truly v 0.09999d0)))
      (is (= 4 (qvm::sample-wavefunction-as-distribution-in-parallel-truly v 0.1d0)))
      (is (= 4 (qvm::sample-wavefunction-as-distribution-in-parallel-truly v 0.10001d0))))

    ;; A 1q case.
    (let ((v (test-vector 0.2 0.8)))
      (is (= 0 (qvm::sample-wavefunction-as-distribution-in-parallel-truly v 0.0d0)))
      (is (= 0 (qvm::sample-wavefunction-as-distribution-in-parallel-truly v 0.1d0)))
      (is (= 1 (qvm::sample-wavefunction-as-distribution-in-parallel-truly v 0.2d0)))
      (is (= 1 (qvm::sample-wavefunction-as-distribution-in-parallel-truly v 0.8d0))))))

(deftest test-measure-all ()
  "Test that we can measure all qubits successfully in a few cases."
  (with-execution-modes (:compile :interpret)
    (let ((px (list
               (with-output-to-quil "I 0" "I 1" "I 2")
               (with-output-to-quil "X 0" "I 1" "I 2")
               (with-output-to-quil "I 0" "X 1" "I 2")
               (with-output-to-quil "X 0" "X 1" "I 2")
               (with-output-to-quil "I 0" "I 1" "X 2")
               (with-output-to-quil "X 0" "I 1" "X 2")
               (with-output-to-quil "I 0" "X 1" "X 2")
               (with-output-to-quil "X 0" "X 1" "X 2"))))
      (loop :for i :from 0
            :for p :in px
            :for bits := (list (ldb (byte 1 0) i)
                               (ldb (byte 1 1) i)
                               (ldb (byte 1 2) i))
            :do (let ((qvm (make-qvm 3)))
                  (qvm:load-program qvm p)
                  (qvm:run qvm)
                  (multiple-value-bind (qvm measured-bits)
                      (qvm:measure-all qvm)
                    (is (every #'= bits measured-bits))
                    (is (= 1 (qvm::nth-amplitude qvm i)))))))))


(deftest test-measure-all-basic-noise-qvm ()
  "Test that we can measure all qubits successfully in a few cases."
  (with-execution-modes (:compile :interpret)
    (let ((px (list
               (with-output-to-quil "I 0" "I 1" "I 2")
               (with-output-to-quil "X 0" "I 1" "I 2")
               (with-output-to-quil "I 0" "X 1" "I 2")
               (with-output-to-quil "X 0" "X 1" "I 2")
               (with-output-to-quil "I 0" "I 1" "X 2")
               (with-output-to-quil "X 0" "I 1" "X 2")
               (with-output-to-quil "I 0" "X 1" "X 2")
               (with-output-to-quil "X 0" "X 1" "X 2"))))
      (loop :for i :from 0
            :for p :in px
            :for bits := (list (ldb (byte 1 0) i)
                               (ldb (byte 1 1) i)
                               (ldb (byte 1 2) i))
            :do (let ((qvm (make-instance 'basic-noise-qvm :number-of-qubits 3 
                                                           :avg-gate-time 1)))
                  (qvm:load-program qvm p)
                  (qvm:run qvm)
                  (multiple-value-bind (qvm measured-bits)
                      (qvm:measure-all qvm)
                    (is (every #'= bits measured-bits))
                    (is (= 1 (qvm::nth-amplitude qvm i)))))))))

(deftest test-out-of-bounds-measurement ()
  "Test that measuring a qubit out-of-bounds is an error."
  (signals error (qvm:measure (qvm:make-qvm 1) -1))
  (signals error (qvm:measure (qvm:make-qvm 1) 1))
  (not-signals error (qvm:measure (qvm:make-qvm 1) 0)))

(deftest test-sampling-avoids-zero-probability-states ()
  "Samplers never choose a basis state with zero probability, even at the extremes of the random draw."
  (let ((cdf (qvm::cumulative-distribution-function (make-vector 4 0 1 0 0))))
    (is (= 1 (qvm::sample-cumulative-distribution cdf 0.0d0)))
    (is (= 1 (qvm::sample-cumulative-distribution cdf (- 1 double-float-epsilon)))))
  ;; A total probability rounded below one.
  (let ((cdf (make-array 3 :element-type 'qvm:flonum :initial-contents '(0.5d0 0.999d0 0.999d0))))
    (is (= 0 (qvm::sample-cumulative-distribution cdf 0.0d0)))
    (is (= 1 (qvm::sample-cumulative-distribution cdf 0.6d0)))
    (is (= 1 (qvm::sample-cumulative-distribution cdf (- 1 double-float-epsilon)))))
  (is (= 0 (qvm::sample-wavefunction-as-distribution-in-parallel-truly (make-vector 2 1 0) 1.0d0)))
  (is (every (lambda (i) (= i 1))
             (qvm::sample-wavefunction-multiple-times (make-vector 4 0 1 0 0) 100))))

(deftest test-parallel-sums-are-reproducible ()
  "Parallel sums don't depend on the order in which workers finish."
  (let* ((n (expt 2 (1+ qvm::*qubits-required-for-parallelization*)))
         (v (qvm::make-lisp-cflonum-vector n)))
    (dotimes (i n)
      (setf (aref v i) (qvm:cflonum (/ (1+ (mod (* i 7919) 1009)) 1009.0d0))))
    (let ((sum (qvm::psum #'qvm:probability v)))
      (is (loop :repeat 20 :always (= sum (qvm::psum #'qvm:probability v)))))))