;;;; tests/sbcl-intrinsics.lisp
;;;;
;;;; Author: Cole Scott

(in-package #:qvm-tests)

(deftest test-avx2-simple-matrix-mult ()
  "Test basic matrix multiplication using AVX2."
  (skip-unless (qvm::avx2-supported-p))
  (let* ((mat (make-array '(2 2) :initial-contents '((#C(1d0 2d0) #C(3d0 4d0)) (#C(5d0 6d0) #C(7d0 8d0)))))     
         (a #C(1d0 2d0))
         (b #C(3d0 4d0))
         (expected-p #C(-10d0 28d0))
         (expected-q #C(-18d0 68d0))
         (v (aref mat 0 0))
         (x (aref mat 0 1))
         (y (aref mat 1 0))
         (z (aref mat 1 1)))
    (multiple-value-bind (vyr vyi xzr xzi)
        (qvm-intrinsics::2x2matrix-to-simd v x y z)
      (multiple-value-bind (p q)
          (qvm-intrinsics::matmul2-simd vyr vyi xzr xzi a b)
        (is (cflonum= p expected-p))
        (is (cflonum= q expected-q))))))

(deftest test-avx2-matmul2-vector-simd ()
  "Test that matmul2-vector-simd multiplies vectors correctly"
  (skip-unless (qvm::avx2-supported-p))
  (let ((mat (make-array '(2 2) :element-type '(complex double-float) :initial-contents '((#C(1d0 2d0) #C(3d0 4d0)) (#C(5d0 6d0) #C(7d0 8d0)))))     
         (vec (make-array '(2) :element-type '(complex double-float) :initial-contents '(#C(1d0 2d0) #C(3d0 4d0))))
         (res (make-array '(2) :element-type '(complex double-float) :initial-contents '(#C(-10d0 28d0) #C(-18d0 68d0)))))
    (qvm-intrinsics::matmul2-vector-simd mat vec)
    (is (every #'cflonum= vec res))))

(deftest test-avx2-matmul2-random ()
  "Test avx version of matmul4 by comparing to normal one 100 times"
  (skip-unless (qvm::avx2-supported-p))
  (let ((mat (make-array '(2 2) :element-type '(complex double-float)))
        (vec1 (make-array '(2) :element-type '(complex double-float)))
        (vec2 (make-array '(2) :element-type '(complex double-float))))
    (loop :repeat 100 :do
      (dotimes (i 2)
        (let ((num (complex (random 1d0) (random 1d0))))
          (setf (aref vec1 i) num
                (aref vec2 i) num)))
      (dotimes (i 2)
        (dotimes (j 2)
          (setf (aref mat i j) (complex (random 1d0) (random 1d0)))))
      (qvm::matmul2 mat vec1 vec2)
      (qvm-intrinsics::matmul2-vector-simd mat vec1)
      (is (every #'cflonum= vec1 vec2))))
  nil)

(deftest test-avx2-matmul4-random ()
  "Test avx version of matmul4 by comparing to normal one 100 times"
  (skip-unless (qvm::avx2-supported-p))
  (let ((mat (make-array '(4 4) :element-type '(complex double-float)))
        (vec1 (make-array '(4) :element-type '(complex double-float)))
        (vec2 (make-array '(4) :element-type '(complex double-float))))
    (loop :repeat 100 :do
      (dotimes (i 4)
        (let ((num (complex (random 1d0) (random 1d0))))
          (setf (aref vec1 i) num
                (aref vec2 i) num)))
      (dotimes (i 4)
        (dotimes (j 4)
          (setf (aref mat i j) (complex (random 1d0) (random 1d0)))))
      (qvm::matmul4 mat vec1 vec2)
      (qvm-intrinsics::matmul4-vector-simd mat vec1)
      (is (every #'cflonum= vec1 vec2))))
  nil)

(deftest test-avx2-indexed-matmuls ()
  "The AVX2 multiplications that load the vector from an array compute exactly what the others do."
  (skip-unless (qvm::avx2-supported-p))
  (let ((*random-state* (sb-ext:seed-random-state 1415))
        (vector (make-array 8 :element-type '(complex double-float))))
    (flet ((random-complex ()
             (complex (- (random 2d0) 1d0) (- (random 2d0) 1d0))))
      (loop :repeat 100 :do
        (map-into vector #'random-complex)
        (destructuring-bind (i0 i1 i2 i3 &rest rest) (alexandria:shuffle (alexandria:iota 8))
          (declare (ignore rest))
          (multiple-value-bind (m0r m0i m1r m1i)
              (qvm-intrinsics::2x2matrix-to-simd (random-complex) (random-complex)
                                                 (random-complex) (random-complex))
            (is (equal (multiple-value-list
                        (qvm-intrinsics::matmul2-simd m0r m0i m1r m1i (aref vector i0) (aref vector i1)))
                       (multiple-value-list
                        (qvm-intrinsics::matmul2-simd-indexed m0r m0i m1r m1i vector i0 i1)))))
          (multiple-value-bind (m0r m0i m1r m1i m2r m2i m3r m3i)
              (qvm-intrinsics::2x4matrix-to-simd (random-complex) (random-complex)
                                                 (random-complex) (random-complex)
                                                 (random-complex) (random-complex)
                                                 (random-complex) (random-complex))
            (is (equal (multiple-value-list
                        (qvm-intrinsics::matmul4-simd-half m0r m0i m1r m1i m2r m2i m3r m3i
                                                           (aref vector i0) (aref vector i1)
                                                           (aref vector i2) (aref vector i3)))
                       (multiple-value-list
                        (qvm-intrinsics::matmul4-simd-half-indexed m0r m0i m1r m1i m2r m2i m3r m3i
                                                                   vector i0 i1 i2 i3)))))))))
  nil)

(deftest test-avx2-kernels-match-reference ()
  "The AVX2 kernels, like the portable ones, apply dense operators on one or two qubits like explicit summation does, serially and in parallel."
  (skip-unless (qvm::avx2-supported-p))
  (let ((*random-state* (sb-ext:seed-random-state 1414)))
    (dotimes (trial 12)
      (let* ((k (1+ (random 2)))
             (n (+ k (random 4)))
             (qubits (subseq (alexandria:shuffle (alexandria:iota n)) 0 k))
             (matrix (random-matrix k))
             (wf (random-state-vector n))
             (expected (reference-apply-operator matrix wf qubits)))
        (dolist (avx2 '(t nil))
          (dolist (threshold '(30 1))
            (let ((qvm::*avx2-kernels* avx2)
                  (qvm:*qubits-required-for-parallelization* threshold)
                  (result (copy-seq wf)))
              (qvm:apply-matrix-operator matrix result (apply #'qvm::nat-tuple qubits))
              (is (> 1d-12 (max-difference expected result))))))))))
