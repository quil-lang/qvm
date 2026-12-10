;;;; tests/stabilizer-qvm-tests.lisp
;;;;
;;;; Author: Andrew Shi

(in-package #:qvm-tests)

(defun test-quickrun (qvm prog)
  (qvm::load-program qvm prog)
  (qvm::run qvm))

(deftest test-stabilizer-zero-state ()
  (let ((pure-qvm (qvm::make-qvm 10))
        (stab-qvm (qvm::make-stabilizer-qvm 10)))
    (is (every #'quil::double~
               (qvm::amplitudes pure-qvm)
               (cl-quil.clifford::tableau-wavefunction (qvm::stabilizer-qvm-tableau stab-qvm))))))

(deftest test-stabilizer-bell-state ()
  (let ((pure-qvm (qvm::make-qvm 2))
        (stab-qvm (qvm::make-stabilizer-qvm 2))
        (program (cl-quil::parse-quil "H 0
CNOT 0 1
S 1")))
    (test-quickrun pure-qvm program)
    (test-quickrun stab-qvm program)
    (is (every #'quil::double~
               (qvm::amplitudes pure-qvm)
               (cl-quil.clifford::tableau-wavefunction (qvm::stabilizer-qvm-tableau stab-qvm))))))

(deftest test-stabilizer-nonclifford ()
  (let ((pure-qvm (qvm::make-qvm 2))
        (stab-qvm (qvm::make-stabilizer-qvm 2))
        (program (cl-quil::parse-quil "T 0")))
    (test-quickrun pure-qvm program)
    (signals simple-error
      (test-quickrun stab-qvm program))))

(deftest test-random-qvm-vs-chp-small ()
  (let ((n 3))
    (dotimes (i 100)
      (multiple-value-bind (chp-code quil-code) (cl-quil.clifford::random-chp-and-quil n 3)
        (let ((pure-qvm (qvm::make-qvm n))
              (chp-tab (cl-quil.clifford::make-tableau-zero-state n)))
          (test-quickrun pure-qvm (cl-quil:parse-quil quil-code))
          (cl-quil.clifford::interpret-chp chp-code chp-tab :silent t)
          (is (cl-quil.clifford::global-phase~
               (qvm::amplitudes pure-qvm)
               (cl-quil.clifford::tableau-wavefunction chp-tab))))))))

(deftest test-random-qvm-vs-chp-medium ()
  (let ((n 10))
    (dotimes (i 100)
      (multiple-value-bind (chp-code quil-code) (cl-quil.clifford::random-chp-and-quil n 50)
        (let ((pure-qvm (qvm::make-qvm n))
              (chp-tab (cl-quil.clifford::make-tableau-zero-state n)))
          (test-quickrun pure-qvm (cl-quil:parse-quil quil-code))
          (cl-quil.clifford::interpret-chp chp-code chp-tab :silent t)
          (is (cl-quil.clifford::global-phase~
               (qvm::amplitudes pure-qvm)
               (cl-quil.clifford::tableau-wavefunction chp-tab))))))))

(deftest test-random-qvm-vs-chp-large ()
  (let ((n 15))
    (dotimes (i 50)
      (multiple-value-bind (chp-code quil-code) (cl-quil.clifford::random-chp-and-quil n 100)
        (let* ((pure-qvm (qvm::make-qvm n))
               (chp-tab (cl-quil.clifford::make-tableau-zero-state n)))
          (test-quickrun pure-qvm (cl-quil:parse-quil quil-code))
          (cl-quil.clifford::interpret-chp chp-code chp-tab :silent t)
          (is (cl-quil.clifford::global-phase~
               (qvm::amplitudes pure-qvm)
               (cl-quil.clifford::tableau-wavefunction chp-tab))))))))

(deftest test-random-stabilizer-vs-chp ()
  (let ((n 10))
    (dotimes (i 200)
      (multiple-value-bind (chp-code quil-code) (cl-quil.clifford::random-chp-and-quil n 10)
        (let* ((qvm (qvm::make-stabilizer-qvm n))
               (tab (cl-quil.clifford::make-tableau-zero-state n)))
          (test-quickrun qvm (cl-quil:parse-quil quil-code))
          (cl-quil.clifford::interpret-chp chp-code tab :silent t)
          ;; Print the error-causing program
          (unless (every #'quil::double~
                         (cl-quil.clifford::tableau-wavefunction (qvm::stabilizer-qvm-tableau qvm))
                         (cl-quil.clifford::tableau-wavefunction tab))
            (format t "~%~A~%" quil-code))
          (is (every #'quil::double~
                     (cl-quil.clifford::tableau-wavefunction (qvm::stabilizer-qvm-tableau qvm))
                     (cl-quil.clifford::tableau-wavefunction tab))))))))

(deftest test-one-qubit-one-clifford ()
  (dotimes (i 100)
    (let* ((n 3)
           (pure-qvm (qvm::make-qvm n))
           (stab-qvm (qvm::make-stabilizer-qvm n))
           (program (qvm::random-clifford-program 1 1 n)))
      (test-quickrun pure-qvm program)
      (test-quickrun stab-qvm program)
      (is (cl-quil.clifford::global-phase~
               (qvm::amplitudes pure-qvm)
               (cl-quil.clifford::tableau-wavefunction (qvm::stabilizer-qvm-tableau stab-qvm)))))))

(deftest test-two-qubit-one-clifford ()
  (dotimes (i 100)
    (let* ((n 3)
           (pure-qvm (qvm::make-qvm n))
           (stab-qvm (qvm::make-stabilizer-qvm n))
           (program (qvm::random-clifford-program 1 2 n)))
      (test-quickrun pure-qvm program)
      (test-quickrun stab-qvm program)
      (is (cl-quil.clifford::global-phase~
               (qvm::amplitudes pure-qvm)
               (cl-quil.clifford::tableau-wavefunction (qvm::stabilizer-qvm-tableau stab-qvm)))))))

(deftest test-one-qubit-two-clifford ()
  (dotimes (i 100)
    (let* ((n 3)
           (pure-qvm (qvm::make-qvm n))
           (stab-qvm (qvm::make-stabilizer-qvm n))
           (program (qvm::random-clifford-program 2 1 n)))
      (test-quickrun pure-qvm program)
      (test-quickrun stab-qvm program)
      (is (cl-quil.clifford::global-phase~
               (qvm::amplitudes pure-qvm)
               (cl-quil.clifford::tableau-wavefunction (qvm::stabilizer-qvm-tableau stab-qvm)))))))

(deftest test-two-qubit-two-clifford ()
  (dotimes (i 100)
    (let* ((n 3)
           (pure-qvm (qvm::make-qvm n))
           (stab-qvm (qvm::make-stabilizer-qvm n))
           (program (qvm::random-clifford-program 2 2 n)))
      (test-quickrun pure-qvm program)
      (test-quickrun stab-qvm program)
      (is (cl-quil.clifford::global-phase~
               (qvm::amplitudes pure-qvm)
               (cl-quil.clifford::tableau-wavefunction (qvm::stabilizer-qvm-tableau stab-qvm)))))))

(deftest test-hella-random-cliffords ()
  (dotimes (i 100)
    (let* ((n 10)
           (pure-qvm (qvm::make-qvm n))
           (stab-qvm (qvm::make-stabilizer-qvm n))
           (program (qvm::random-clifford-program 10 5 n)))
      (test-quickrun pure-qvm program)
      (test-quickrun stab-qvm program)
      (is (cl-quil.clifford::global-phase~
           (qvm::amplitudes pure-qvm)
           (cl-quil.clifford::tableau-wavefunction (qvm::stabilizer-qvm-tableau stab-qvm)))))))

(deftest test-clifford-matrix-conversions ()
  (loop :for i :from 1 :to 4 :do
    (loop :repeat 100
          :for c := (cl-quil.clifford::random-clifford i)
          :for m := (cl-quil.clifford::clifford-to-matrix c)
          :for d := (cl-quil.clifford::matrix-to-clifford m)
          :do (is (cl-quil.clifford::clifford= c d)))))

(deftest test-stabilizer-qvm-gate-identity ()
  "The stabilizer QVM distinguishes gates by their definitions and parameters, not their names."
  (flet ((measured-bit (program)
           (let ((qvm (qvm::make-stabilizer-qvm 1))
                 (pp (quil:parse-quil program)))
             (load-program qvm pp :supersede-memory-subsystem t)
             (run qvm)
             (qvm:memory-ref qvm "ro" 0))))
    (is (= 0 (measured-bit "DEFGATE LOCALDEF:
    1, 0
    0, 1
DECLARE ro BIT
LOCALDEF 0
MEASURE 0 ro")))
    (is (= 1 (measured-bit "DEFGATE LOCALDEF:
    0, 1
    1, 0
DECLARE ro BIT
LOCALDEF 0
MEASURE 0 ro")))
    (is (= 1 (measured-bit "DECLARE ro BIT; RX(pi) 0; MEASURE 0 ro")))
    (is (= 0 (measured-bit "DECLARE ro BIT; RX(pi) 0; RX(-pi) 0; MEASURE 0 ro")))
    (is (= 1 (measured-bit "DECLARE ro BIT; DECLARE theta REAL; MOVE theta 3.141592653589793; RX(theta) 0; MEASURE 0 ro")))
    (is (= 1 (measured-bit "DECLARE ro BIT; H 0; DAGGER S 0; DAGGER S 0; H 0; MEASURE 0 ro")))))
(deftest test-stabilizer-qvm-seeded-measurements ()
  "A seeded random state makes the stabilizer QVM's measurements reproducible."
  (flet ((measurements ()
           (let ((qvm (qvm::make-stabilizer-qvm 1)))
             (load-program qvm (quil:parse-quil "DECLARE ro BIT; RESET; H 0; MEASURE 0 ro")
                           :supersede-memory-subsystem t)
             ;; Perturb the global CL:RANDOM state, which mustn't matter.
             (cl:random 1000)
             (qvm:with-random-state ((qvm:seeded-random-state 42))
               (loop :repeat 32
                     :collect (progn
                                (run qvm)
                                (qvm:memory-ref qvm "ro" 0)))))))
    (let ((first (measurements)))
      (is (equal first (measurements)))
      (is (< 0 (count 1 first) 32)))))