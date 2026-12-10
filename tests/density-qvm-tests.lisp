;;;; density-qvm-tests.lisp
;;;;
;;;; Author: Erik Davis

(in-package #:qvm-tests)

(defun density-matrix-trace (qvm)
  "Compute the trace of the density matrix associated with density qvm."
  (let ((sum (flonum 0))
        (density-matrix (qvm::matrix-view (qvm::state qvm))))
    ;; This is a sum along the diagonal of the density-matrix
    (dotimes (i (expt 2 (qvm::number-of-qubits qvm)) sum)
      (incf sum (realpart (aref density-matrix i i))))))


(defun density-matrix-purity (qvm)
  "Compute the purity aka tr(ρ^2)."
  (let* ((n (expt 2 (number-of-qubits qvm)))
         (density-mat (magicl:from-array (qvm::amplitudes qvm)
                                        (list n n)
                                        :type '(complex double-float)))
         (squared     (magicl:@ density-mat density-mat)))
    (realpart (magicl:trace squared))))

(deftest test-density-qvm-parametric-gate ()
  "Density qvm can apply parametric gates."
    (let* ((qvm (qvm::make-density-qvm 1)))
      (load-program qvm (with-output-to-quil
                          "DEFGATE G(%a):"
                          "    cos(%a), sin(%a)"
                          "    -sin(%a), cos(%a)"
                          "G(0.0) 0"))
      (run qvm)
      (is (double-float= 1 (realpart (aref (qvm::matrix-view (qvm::state qvm)) 0 0)) 1/10000))))

(deftest test-density-qvm-force-measurement-1q ()
  "Measurement on 1q density matrix qvm behaves as expected."
  (let ((qvm (qvm::make-density-qvm 1)))
    (qvm::load-program qvm (with-output-to-quil "H 0"))
    (run qvm)
    (qvm::force-measurement 1 0 (qvm::state qvm) 0.5)
    (is (double-float= 1 (density-matrix-trace qvm)))
    (is (double-float= 1 (realpart
                          (aref (qvm::matrix-view (qvm::state qvm)) 1 1))))))

(deftest test-density-qvm-force-measurement-4q ()
  "Measurement on 4q density matrix qvm is trace preserving."
  (let ((qvm (qvm::make-density-qvm 4))
        (pp (with-output-to-quil
              "H 0"
              "CNOT 0 1"
              "CNOT 1 3"
              "H 3")))
    (load-program qvm pp)
    (run qvm)
    (is (qvm-tests::double-float= 1 (density-matrix-trace qvm)))
    (let ((p (qvm::get-excited-state-probability (qvm::state qvm) 3)))
      (qvm::force-measurement 1 3 (qvm::state qvm) p)
      (is (qvm-tests::double-float= 1 (density-matrix-trace qvm))))))

(defun load-density-from-matrix (qvm mat)
  "Overwrites the density matrix of the density-qvm QVM with values from the magicl matrix MAT."
  (check-type mat magicl:matrix)
  (assert (equal (array-dimensions (qvm::matrix-view (qvm::state qvm)))
                 (list (magicl:nrows mat) (magicl:ncols mat)))
          (mat)
          "Density matrix is of wrong size")
  (let ((density-matrix (qvm::matrix-view (qvm::state qvm))))
    (destructuring-bind (rows cols) (array-dimensions density-matrix)
      (dotimes (i rows qvm)
        (dotimes (j cols)
          (setf (aref density-matrix i j)
                (cflonum (magicl:tref mat i j))))))))

(defun make-1q-mixture (p)
  (check-type p (real 0 1))
  (let ((qvm (qvm::make-density-qvm 1))
        (mat (magicl:from-diag (list (- 1 p) p))))
    (load-density-from-matrix qvm mat)))

(defun make-2q-with-1q-mixed (p)
  (check-type p (real 0 1))
  (let* ((qvm (qvm::make-density-qvm 2))
         (q   (- 1 p))
         (mat1 (magicl:from-diag (list q p)))
         (mat2 (magicl:const 0.5 '(2 2) :type '(complex double-float)))
         (mat (magicl:kron mat1 mat2)))
    (load-density-from-matrix qvm mat)))


(deftest test-density-qvm-1q-purity ()
  "Tests that unitary evolution preserves purity."
  (dolist (p '(0.1 0.4 0.5 0.6 0.9))
    (let ((expected-purity (+ (expt (- 1 p) 2) (expt p 2)))
          (qvm (make-1q-mixture p)))
      (is (double-float= (density-matrix-purity qvm) expected-purity))
      (load-program qvm (with-output-to-quil "H 0"))
      (run qvm)
      (is (double-float= (density-matrix-purity qvm) expected-purity)))))

(deftest test-density-qvm-2q-purity ()
  "Tests that unitary evolution preserves purity."
  (dolist (p '(0.1 0.4 0.5 0.6 0.9))
    (let ((expected-purity (+ (expt (- 1 p) 2) (expt p 2)))
          (qvm (make-2q-with-1q-mixed p)))
      (is (double-float= (density-matrix-purity qvm) expected-purity))
      (load-program qvm (with-output-to-quil "CNOT 0 1"))
      (run qvm)
      (is (double-float= (density-matrix-purity qvm) expected-purity)))))

(deftest test-density-qvm-noisy-readout ()
  "Test that the noisy readout behaves as expected."
  (test-noisy-readout-2q-qvm (make-density-qvm 2 :classical-memory-subsystem nil)))

;;; Shamelessly stolen from noisy-qvm-tests.lisp
;;; This shouldn't work anymore because I decoupled readout povms from density-qvm AND there isn't a measure-all defined for density-qvm. I commented out the end test
(deftest test-density-qvm-noisy-measure-all ()
  "Test that MEASURE-ALL works correctly for noisy readout"
  (let ((p (with-output-to-quil
             (write-line "X 0")
             (write-line "X 1")))
        (tries 500)
        (results-desired '((1 1)
                           (1 0)))
        (qvm (make-density-qvm 2 :classical-memory-subsystem nil)))
    (qvm:load-program qvm p :supersede-memory-subsystem t)
    (loop :while (and (plusp (length results-desired))
                      (plusp tries))
          :do (decf tries)
              (let* ((qvm-final (progn
                                  (qvm::reset-quantum-state qvm)
                                  (qvm::set-readout-povm qvm 1 '(0.8d0 0.1d0
                                                                 0.2d0 0.9d0))
                                  (qvm:run qvm))))
                (multiple-value-bind (qvm-final measured-bits)
                    (measure-all qvm-final)
                  (declare (ignore qvm-final))
                  (setf results-desired
                        (remove measured-bits results-desired :test #'equalp)))))
    (is (plusp tries))))

(deftest test-density-qvm-1q-measure-discard ()
  "Test that measure discard behaves as expected."
  ;; We prepare the pure state (1/sqrt(2))(|0> - |1>). If we were to
  ;; measure and record the outcome, we would know with certainty
  ;; which of |0> or |1> the state had collapsed into. If we discard
  ;; that outcome (in some sense) then we should find ourselves in the
  ;; mixed state |ψ> = 1/2 (|0><0| + |1><1|)
  (let ((p (quil:parse-quil "H 0
MEASURE 0"))
        (qvm (make-density-qvm 1)))
    (load-program qvm p)
    (run qvm)
    (let ((mat (qvm::matrix-view (qvm::state qvm))))
      (is (double-float= (realpart (aref mat 1 1)) 0.5))
      (is (double-float= (realpart (aref mat 0 0)) 0.5)))))

(deftest test-density-qvm-noisy-x-gate ()
  "Test a noisy X gate with bit flip probability px = 1.0 on the DENSITY-QVM."
  (let ((p (with-output-to-quil
             "DECLARE ro BIT"
             "X 0"
             "MEASURE 0 ro"))
        (qvm (make-instance 'qvm:density-qvm :classical-memory-subsystem nil
                                             :number-of-qubits 2)))
    (set-noisy-gate qvm "X" '(0) (qvm::make-pauli-perturbed-1q-gate "X" 1.0 0.0 0.0))
    (qvm:load-program qvm p :supersede-memory-subsystem t)
    (run qvm)
    (is (= 0 (memory-ref qvm "ro" 0)))))

(deftest test-density-qvm-default-state ()
  "Density QVMs made without a state get a full density matrix."
  (dolist (class '(qvm:density-qvm qvm::mixed-state-qvm))
    (let ((qvm (make-instance class :number-of-qubits 3)))
      (is (= 64 (length (qvm::amplitudes qvm))))
      (is (= 3 (qvm::num-qubits (qvm::state qvm))))
      (is (= 1 (density-matrix-trace qvm)))))
  ;; A vector with 2^(2n+1) elements isn't a density matrix.
  (signals error (make-instance 'qvm:density-matrix-state
                                :num-qubits 1
                                :elements-vector (qvm::make-lisp-cflonum-vector 8)))
  ;; A state too small for the QVM is rejected.
  (signals error (make-instance 'qvm:density-qvm
                                :number-of-qubits 3
                                :state (qvm:make-density-matrix-state 2))))

(deftest test-density-qvm-reset-qubit ()
  "Resetting one qubit of a Bell pair leaves the other one maximally mixed."
  (let ((qvm (qvm:make-density-qvm 2)))
    (load-program qvm (quil:parse-quil "H 0; CNOT 0 1; RESET 1"))
    (run qvm)
    (let ((rho (qvm::matrix-view (qvm::state qvm))))
      (dotimes (i 4)
        (dotimes (j 4)
          (is (cflonum= (if (and (= i j) (< i 2)) 1/2 0) (aref rho i j) 1d-12)))))))

(deftest test-density-qvm-gate-modifiers ()
  "Gates with modifiers act on density matrices as they do on wavefunctions."
  (let* ((program (quil:parse-quil "H 0; CONTROLLED X 0 1; DAGGER S 1; FORKED RX(pi/2, pi/3) 1 2; DAGGER CONTROLLED RY(0.7) 2 0"))
         (density-qvm (qvm:make-density-qvm 3))
         (pure-qvm (qvm:make-qvm 3)))
    (load-program density-qvm program)
    (run density-qvm)
    (load-program pure-qvm program)
    (run pure-qvm)
    (let ((rho (qvm::matrix-view (qvm::state density-qvm)))
          (psi (qvm::amplitudes pure-qvm)))
      (dotimes (i 8)
        (dotimes (j 8)
          (is (cflonum= (* (aref psi i) (conjugate (aref psi j))) (aref rho i j) 1d-10)))))))

(deftest test-noisy-gate-definitions-ignore-modified-gates ()
  "A noisy definition of a gate doesn't apply to that gate with modifiers."
  (let ((identity (list (magicl:eye 2 :type '(complex double-float)))))
    (flet ((excited-probability (qvm program)
             (qvm::set-noisy-gate qvm "X" '(0) identity)
             (load-program qvm (quil:parse-quil program))
             (run qvm)
             (qvm::get-excited-state-probability (qvm::state qvm) 0)))
      (dolist (make-qvm (list (lambda () (qvm:make-density-qvm 1))
                              (lambda () (make-instance 'qvm:noisy-qvm :number-of-qubits 1))))
        (is (double-float= 0 (excited-probability (funcall make-qvm) "X 0") 1d-12))
        (is (double-float= 1 (excited-probability (funcall make-qvm) "DAGGER X 0") 1d-12))))))

(deftest test-density-kraus-action ()
  ;; For a pure input, the output is a sum of positive outer products.
  ;; Use ordinary wavefunction evolution on each Kraus branch as a reference.
  (qvm::with-random-state ((qvm:seeded-random-state 2917))
    (let* ((damping (qvm:damping-kraus-map 2d0 1d0))
           (dephasing (qvm:dephasing-kraus-map 3d0 1d0))
           (pair (qvm:kraus-kron damping dephasing))
           (two-terms (qvm:kraus-kron damping (list (magicl:eye 2 :type '(complex double-float)))))
           (wide (qvm:kraus-kron pair (list (magicl:kron
                                             (quil:gate-matrix (quil:gate-definition-to-gate
                                                                (quil:lookup-standard-gate "S")))
                                             (magicl:eye 2 :type '(complex double-float))))))
           (psi (qvm::randomize-wavefunction (qvm::make-lisp-cflonum-vector 16)))
           (state (qvm:make-density-matrix-state 4))
           (rho (qvm::matrix-view state)))
      (dolist (case (list (list damping '(3)) (list dephasing '(0))
                          (list (qvm:depolarizing-kraus-map .8d0) '(2))
                          (list pair '(0 2)) (list pair '(2 0)) (list two-terms '(1 3))
                          (list wide '(1 3 2 0))))
        (destructuring-bind (matrices qubits) case
          (let ((expected (qvm::make-matrix 16))
                (channel (qvm::convert-to-kraus-list matrices)))
            (dolist (k matrices)
              (let ((branch (copy-seq psi)))
                (qvm::apply-matrix-operator (qvm::magicl-matrix-to-quantum-operator k)
                                            branch (apply #'qvm::nat-tuple qubits))
                (dotimes (i 16)
                  (dotimes (j 16)
                    (incf (aref expected i j) (* (aref branch i) (conjugate (aref branch j))))))))
            (dolist (limit '(1 19))
              (let ((qvm::*qubits-required-for-parallelization* limit))
                (dotimes (i 16)
                  (dotimes (j 16)
                    (setf (aref rho i j) (* (aref psi i) (conjugate (aref psi j))))))
                (qvm:apply-gate-to-state channel state qubits)
                (is (< (abs (- 1 (loop :for i :below 16 :sum (aref rho i i)))) 1d-12))
                (is (loop :for i :below 256
                          :always (< (abs (- (row-major-aref expected i) (row-major-aref rho i)))
                                     1d-12)))))))))))

(deftest test-density-discard-keeps-within-outcome-coherence ()
  (let* ((qvm (qvm:make-density-qvm 3))
         (rho (qvm::matrix-view (qvm::state qvm)))
         (psi (qvm::wf 1 #c(0 1) 3 #c(2 -1) #c(-1 3) 2 1 -2)))
    (dolist (limit '(1 19))
      (let ((qvm::*qubits-required-for-parallelization* limit))
        (dotimes (q 3)
          (dotimes (i 8)
            (dotimes (j 8)
              (setf (aref rho i j) (* (aref psi i) (conjugate (aref psi j))))))
          (load-program qvm (quil:parse-quil (format nil "MEASURE ~D" q)))
          (run qvm)
          (dotimes (i 8)
            (dotimes (j 8)
              (is (= (aref rho i j)
                     (if (= (ldb (byte 1 q) i) (ldb (byte 1 q) j))
                         (* (aref psi i) (conjugate (aref psi j))) 0))))))))))

(deftest test-density-concurrent-parameterized-gate ()
  (let ((rx (quil:gate-definition-to-gate (quil:lookup-standard-gate "RX"))))
    (flet ((worker (angle)
             (bt:make-thread
              (lambda ()
                (let* ((state (qvm:make-density-matrix-state 1))
                       (rho (qvm::matrix-view state))
                       (p (expt (sin (/ angle 2)) 2)))
                  (loop :repeat 100
                        :always (progn
                                  (qvm::set-to-zero-state state)
                                  (qvm:apply-gate-to-state rx state '(0) angle)
                                  (< (abs (- (aref rho 1 1) p)) 1d-12))))))))
      (is (every #'identity (mapcar #'bt:join-thread (mapcar #'worker '(.23d0 .97d0 -1.32d0))))))))