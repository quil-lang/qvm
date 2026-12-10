;;;; src/linear-algebra.lisp
;;;;
;;;; Author: Juan M. Bello-Rivas

(in-package #:dqvm2)

(defconstant +foreign-flonum+ (ecase qvm::+octets-per-flonum+
                                (4 :float)
                                (8 :double))
  "Foreign type corresponding to a FLONUM.")

(defconstant +gemm+ (ecase qvm::+octets-per-flonum+
                      (4 #'magicl.blas-cffi::%%cgemm)
                      (8 #'magicl.blas-cffi::%%zgemm))
  "Generalized matrix-matrix multiplication routine.")

(defun compute-matrix-vector-products (matrix input-array output-array start-offset end-offset)
  (magicl.cffi-types:with-array-pointers
      ((ptr-a (let ((storage (magicl::storage matrix)))
                (if (typep storage '(simple-array qvm:cflonum (*)))
                    storage
                    (map '(simple-array qvm:cflonum (*)) #'qvm:cflonum storage)))))
    (let* ((m (magicl:ncols matrix))
           (n (/ (- end-offset start-offset) m))
           (trans (ecase (magicl:layout matrix) (:column-major "N") (:row-major "T"))))

      (cffi:with-foreign-objects ((ptr-m :int32)
                                  (ptr-n :int32)
                                  (alpha +foreign-flonum+ 2)
                                  (beta +foreign-flonum+ 2))
        (setf (cffi:mem-ref ptr-m :int32) m
              (cffi:mem-aref alpha +foreign-flonum+ 0) (qvm:flonum 1)
              (cffi:mem-aref alpha +foreign-flonum+ 1) (qvm:flonum 0)
              (cffi:mem-aref beta +foreign-flonum+ 0) (qvm:flonum 0)
              (cffi:mem-aref beta +foreign-flonum+ 1) (qvm:flonum 0))

        ;; BLAS dimensions are signed ints, even with 64-bit addresses.
        (loop for column from 0 below n by #x7fffffff
              for pos = (* (+ start-offset (* column m)) qvm::+octets-per-cflonum+)
              do (setf (cffi:mem-ref ptr-n :int32) (min (- n column) #x7fffffff))
                 (funcall +gemm+ trans "N" ptr-m ptr-n ptr-m alpha ptr-a ptr-m
                          (static-vector-pointer input-array :offset pos) ptr-m beta
                          (static-vector-pointer output-array :offset pos) ptr-m))))))
