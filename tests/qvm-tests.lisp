;;;; tests/qvm-tests.lisp
;;;;
;;;; Author: Robert Smith

(in-package #:qvm-tests)

(deftest test-complex-double-float-replace ()
  "Test for bug #23 (github) in Clozure CL where REPLACE does not
  faithfully copy from arrays of complex double-floats."
  (let ((a (make-array 4 :element-type '(complex double-float)))
        (b (make-array 4 :element-type '(complex double-float))))
    (dotimes (i 4)
      (setf (aref b i) (complex (* 1.0d0 i) (* 2.0d0 i))))
    (replace a b)
    (is (equalp a b))))

(deftest test-defgate-persistence ()
  (let ((q1 (qvm:make-qvm 1))
        (q2 (qvm:make-qvm 1)))
    (qvm:load-program q1 (with-output-to-quil
                           "DEFGATE A:"
                           "    0, 1"
                           "    1, 0"))
    (qvm:load-program q2 (with-output-to-quil
                           "DEFGATE A:"
                           "    1, 0"
                           "    0, 1"))
    (is (not (eq (qvm::lookup-gate q1 "A")
                 (qvm::lookup-gate q2 "A"))))))

(deftest test-too-many-qubits-in-program-for-qvm ()
  "Test that a program can't be loaded into a QVM with too many qubits."
  (signals error
    (run-program 1 (with-output-to-quil
                     "X 0"
                     "X 1")))
  (signals error
    (let ((q (make-qvm 1)))
      (load-program q (with-output-to-quil
                        "X 0"
                        "X 1")))))

(deftest test-superoperators-with-compilation ()
  "Superoperators apply to compiled programs, and they don't apply to gates with modifiers."
  (let ((identity (list (magicl:eye 2 :type '(complex double-float)))))
    (flet ((excited-probability (program &key (compile-first nil))
             (let ((qvm (qvm:make-qvm 1)))
               (unless compile-first
                 (qvm::set-superoperator qvm "X" '(0) identity))
               (load-program qvm (quil:parse-quil program))
               (when compile-first
                 (qvm::compile-loaded-program qvm)
                 (qvm::set-superoperator qvm "X" '(0) identity))
               (let ((qvm:*compile-before-running* t))
                 (run qvm))
               (qvm:probability (aref (qvm::amplitudes qvm) 1)))))
      (is (double-float= 0 (excited-probability "X 0") 1d-12))
      (is (double-float= 1 (excited-probability "DAGGER X 0") 1d-12))
      ;; A program compiled before superoperators were defined would
      ;; ignore them, so it isn't run.
      (signals error (excited-probability "X 0" :compile-first t)))))