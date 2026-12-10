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

(deftest test-sample-basis-states ()
  "Sampling basis states in one pass over a distribution chooses the basis states that sampling its cumulative distribution function does with the same random numbers."
  (flet ((check (state cdf)
           (let ((uniforms (qvm::random-uniforms 1000)))
             (setf (aref uniforms 0) 0.0d0
                   (aref uniforms 1) (- 1 double-float-epsilon))
             (is (every (lambda (sample r)
                          (= sample (qvm::sample-cumulative-distribution cdf r)))
                        (qvm::sample-basis-states state uniforms)
                        uniforms)))))
    ;; Pure states, with zero and tiny probabilities.
    (dolist (n '(0 1 3 9))
      (let ((wf (qvm::make-lisp-cflonum-vector (expt 2 n))))
        (qvm::randomize-wavefunction wf)
        (dotimes (i (length wf))
          (case (mod i 3)
            (1 (setf (aref wf i) (qvm:cflonum 0)))
            (2 (setf (aref wf i) (* 1d-10 (aref wf i))))))
        (check (make-instance 'qvm:pure-state :num-qubits n :amplitudes wf)
               (qvm::cumulative-distribution-function wf))))
    (check (make-instance 'qvm:pure-state :num-qubits 2 :amplitudes (make-vector 4))
           (qvm::cumulative-distribution-function (make-vector 4)))
    ;; A density matrix with a diagonal entry that rounding has made
    ;; negative.
    (let ((probabilities '(0.2d0 0.0d0 -1d-18 0.3d0 1d-12 0.25d0 0.0d0 0.25d0))
          (state (qvm:make-density-matrix-state 3))
          (sum 0.0d0))
      (loop :for p :in probabilities
            :for i :from 0
            :do (setf (aref (qvm::state-elements state) (* i 9)) (qvm:cflonum p)))
      (check state (map '(vector qvm:flonum) (lambda (p) (incf sum (max 0.0d0 p))) probabilities)))))

(deftest test-map-sampled-basis-states ()
  "Sampling basis states in batches chooses the basis states that sampling a cumulative distribution function does with the same random numbers."
  (let ((wf (qvm::make-lisp-cflonum-vector 8))
        (samples '())
        (num-samples (+ 3 (* 2 (expt 2 16)))))
    (qvm::randomize-wavefunction wf)
    (qvm:with-random-state ((qvm:seeded-random-state 31))
      (qvm::map-sampled-basis-states (lambda (sample) (push sample samples))
                                     (make-instance 'qvm:pure-state :num-qubits 3 :amplitudes wf)
                                     num-samples))
    (is (= num-samples (length samples)))
    (let ((cdf (qvm::cumulative-distribution-function wf)))
      (qvm:with-random-state ((qvm:seeded-random-state 31))
        (is (every (lambda (sample) (= sample (qvm::sample-cumulative-distribution cdf)))
                   (nreverse samples)))))))

#+sbcl
(deftest test-sample-basis-states-space ()
  "Sampling basis states takes no space proportional to the number of basis states."
  (let ((state (make-instance 'qvm:pure-state :num-qubits 20))
        (uniforms (qvm::random-uniforms 10)))
    (qvm::randomize-wavefunction (qvm::amplitudes state))
    ;; The first call may set up the dispatch of the generic function.
    (qvm::sample-basis-states state uniforms)
    (let ((before (sb-ext:get-bytes-consed)))
      (qvm::sample-basis-states state uniforms)
      (is (< (- (sb-ext:get-bytes-consed) before) (expt 2 16))))))

(deftest test-parallel-sums-are-reproducible ()
  "Parallel sums don't depend on the order in which workers finish."
  (let* ((n (expt 2 (1+ qvm::*qubits-required-for-parallelization*)))
         (v (qvm::make-lisp-cflonum-vector n)))
    (dotimes (i n)
      (setf (aref v i) (qvm:cflonum (/ (1+ (mod (* i 7919) 1009)) 1009.0d0))))
    (let ((sum (qvm::psum #'qvm:probability v)))
      (is (loop :repeat 20 :always (= sum (qvm::psum #'qvm:probability v)))))))

(defun program-qvm (program &optional (num-qubits (cl-quil:qubits-needed program)))
  "Make a pure-state QVM of NUM-QUBITS qubits with the memory that PROGRAM declares, and load PROGRAM into it."
  (let ((qvm (qvm:make-qvm num-qubits
                           :classical-memory-model
                           (qvm::memory-descriptors-to-qvm-memory-model
                            (quil:parsed-program-memory-definitions program)))))
    (qvm:load-program qvm program)
    qvm))

(defun step-program (qvm)
  "Execute the program loaded into QVM one instruction at a time, as a debugger does."
  (loop :until (>= (qvm::pc qvm) (qvm::loaded-program-length qvm))
        :do (qvm:transition qvm (qvm::current-instruction qvm)))
  qvm)

(defun collapsed-wavefunction (wavefunction qubits bits)
  "Return the wavefunction that WAVEFUNCTION collapses to when its QUBITS are measured one at a time with the results BITS."
  (let* ((wf (copy-seq wavefunction))
         (state (make-instance 'qvm:pure-state :num-qubits (qvm::wavefunction-qubits wf)
                                               :amplitudes wf)))
    (loop :for q :in qubits
          :for b :in bits
          :do (qvm::force-measurement b q state (qvm::wavefunction-excited-state-probability wf q)))
    wf))

(deftest test-measure-chains-collapse-like-single-measurements ()
  "Running a chain of measurements leaves the state that measuring its qubits one at a time with the same results does."
  (let ((program (with-output-to-quil
                   "DECLARE ro BIT[3]"
                   "MEASURE 3 ro[0]"
                   "MEASURE 1"
                   "MEASURE 3 ro[1]"
                   "MEASURE 0 ro[2]")))
    (with-execution-modes (:interpret :compile)
      (dotimes (trial 10)
        (let* ((qvm (program-qvm program 5))
               (wf (qvm::amplitudes qvm)))
          (qvm::randomize-wavefunction wf)
          (let ((before (copy-seq wf)))
            (qvm:run qvm)
            (let ((b3 (qvm:memory-ref qvm "ro" 0))
                  (b1 (round (qvm::wavefunction-excited-state-probability wf 1)))
                  (b0 (qvm:memory-ref qvm "ro" 2)))
              (is (= b3 (qvm:memory-ref qvm "ro" 1)))
              (is (every #'cflonum= wf (collapsed-wavefunction before '(3 1 3 0) (list b3 b1 b3 b0)))))))))))

(deftest test-measure-chain-statistics ()
  "The results of a chain of measurements are distributed as the joint results of measuring its qubits."
  (let* ((probabilities '(0.05d0 0.1d0 0.15d0 0.2d0 0.0d0 0.25d0 0.15d0 0.1d0))
         (qvm (program-qvm (with-output-to-quil
                             "DECLARE ro BIT[2]"
                             "MEASURE 2 ro[0]"
                             "MEASURE 0 ro[1]")
                           3))
         (trials 20000))
    (with-execution-modes (:interpret)
      (let ((counts (make-array 4 :initial-element 0)))
        (qvm:with-random-state ((qvm:seeded-random-state 2020))
          (dotimes (trial trials)
            (loop :for p :in probabilities
                  :for k :from 0
                  :do (setf (aref (qvm::amplitudes qvm) k)
                            (qvm:cflonum (* (sqrt p) (cis (float k 1.0d0))))))
            (qvm:run qvm)
            (incf (aref counts (+ (* 2 (qvm:memory-ref qvm "ro" 0))
                                  (qvm:memory-ref qvm "ro" 1))))))
        (loop :for (b2 b0) :in '((0 0) (0 1) (1 0) (1 1))
              :for expected := (loop :for p :in probabilities
                                     :for k :from 0
                                     :when (and (= b2 (ldb (byte 1 2) k))
                                                (= b0 (ldb (byte 1 0) k)))
                                       :sum p)
              :do (is (< (abs (- expected (/ (aref counts (+ (* 2 b2) b0)) trials)))
                         0.015)))))))

(deftest test-measure-chains-store-results-in-order ()
  "A chain of measurements stores its results in the order of its instructions, as executing them one at a time does."
  (let ((program (with-output-to-quil
                   "DECLARE ro BIT[4]"
                   "DECLARE alias BIT[2] SHARING ro OFFSET 2 BIT"
                   "DECLARE int INTEGER[2]"
                   "X 0"
                   "X 3"
                   "MEASURE 0 ro[2]"
                   "MEASURE 1 alias[0]"
                   "MEASURE 3 alias[1]"
                   "MEASURE 1 ro[3]"
                   "MEASURE 3 int[1]"
                   "MEASURE 0 ro[0]"
                   "MEASURE 2")))
    (flet ((memory (qvm)
             (list (loop :for k :below 4 :collect (qvm:memory-ref qvm "ro" k))
                   (loop :for k :below 2 :collect (qvm:memory-ref qvm "int" k)))))
      (with-execution-modes (:interpret :compile)
        (let ((chained (qvm:run (program-qvm program)))
              (stepped (step-program (program-qvm program))))
          (is (equal '((1 0 0 0) (0 1)) (memory chained)))
          (is (equal (memory stepped) (memory chained))))))))

(deftest test-measure-chains-entered-by-jumps ()
  "Jumping into the middle of a chain of measurements makes only the measurements after the jump."
  (with-execution-modes (:interpret :compile)
    (let ((qvm (qvm:run (program-qvm (with-output-to-quil
                                       "DECLARE ro BIT[3]"
                                       "H 0"
                                       "X 1"
                                       "X 2"
                                       "JUMP @middle"
                                       "MEASURE 0 ro[0]"
                                       "LABEL @middle"
                                       "MEASURE 1 ro[1]"
                                       "MEASURE 2 ro[2]")))))
      (is (equal '(0 1 1) (loop :for k :below 3 :collect (qvm:memory-ref qvm "ro" k))))
      (is (double-float= 0.5d0 (qvm::wavefunction-excited-state-probability (qvm::amplitudes qvm) 0))))))

(deftest test-measure-chain-errors ()
  "If a measurement in a chain can't store its result, the measurements up to and including it have been made, as when executing them one at a time."
  (with-execution-modes (:interpret)
    (let ((qvm (program-qvm (with-output-to-quil
                              "DECLARE ro BIT[2]"
                              "H 0"
                              "H 1"
                              "H 2"
                              "MEASURE 0 ro[0]"
                              "MEASURE 1 ro[2]"
                              "MEASURE 2 ro[1]"))))
      (signals qvm::memory-index-out-of-bounds (qvm:run qvm))
      (is (= 5 (qvm::pc qvm)))
      (let ((wf (qvm::amplitudes qvm)))
        (is (double-float= (qvm:memory-ref qvm "ro" 0) (qvm::wavefunction-excited-state-probability wf 0)))
        (is (member (qvm::wavefunction-excited-state-probability wf 1) '(0 1) :test #'double-float=))
        (is (double-float= 0.5d0 (qvm::wavefunction-excited-state-probability wf 2)))))))

(deftest test-stepping-through-measurements ()
  "Executing a measurement with TRANSITION, as a debugger does, measures only its qubit, even if more measurements follow it."
  (let ((qvm (program-qvm (with-output-to-quil "H 0" "H 1" "MEASURE 0" "MEASURE 1"))))
    (loop :repeat 3 :do (qvm:transition qvm (qvm::current-instruction qvm)))
    (is (= 3 (qvm::pc qvm)))
    (is (double-float= 0.5d0 (qvm::wavefunction-excited-state-probability (qvm::amplitudes qvm) 1)))))