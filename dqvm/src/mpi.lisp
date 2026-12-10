;;;; src/mpi.lisp
;;;;
;;;; Author: Juan M. Bello-Rivas

(in-package #:dqvm2)

(defun bcast (value)
  "Broadcast an integer from rank zero and return it on every rank."
  (with-static-vector (array 1 :element-type '(unsigned-byte 64) :initial-element value)
    (mpi-bcast array 0)
    (aref array 0)))

(defun barrier (&optional (control-string nil) &rest format-arguments)
  "Enforce an MPI barrier."
  (when control-string
    (apply #'format-log :debug control-string format-arguments))
  (mpi-barrier))

(defun check-mpi (code)
  (unless (zerop code)
    (error "MPI: ~A" (mpi-error-string code))))

(defun abort-mpi-job (condition)
  ;; Reporting can itself fail, particularly for a STORAGE-CONDITION.
  (handler-case
      (progn
        (format *error-output* "~&DQVM rank ~D: ~A~%" (mpi-comm-rank) condition)
        (finish-output *error-output*))
    (serious-condition () nil))
  (mpi-abort :errcode 1)
  ;; A launcher may tear down the job asynchronously after MPI_Abort returns.
  #+sbcl (sb-ext:exit :code 1 :abort t)
  #-sbcl (uiop:quit 1))

(defmacro with-open-mpi-file ((file filename &key output) &body body)
  `(cffi:with-foreign-pointer (,file (dqvm-file-handle-size))
     (check-mpi (dqvm-file-open *standard-communicator* (uiop:native-namestring ,filename)
                                (boolean-bit ,output) ,file))
     ;; A rank cannot collectively close a file while its peers are still
     ;; transferring data. Abort at signal time; close only on normal exit.
     (handler-bind ((serious-condition #'abort-mpi-job))
       (multiple-value-prog1 (progn ,@body)
         (check-mpi (dqvm-file-close ,file))))))

(defclass requests ()
  ((count
    :reader request-count
    :type alexandria:non-negative-fixnum
    :initform 0
    :documentation "Current number of MPI_Requests in use.")
   (total
    :reader total
    :type alexandria:non-negative-fixnum
    :initarg :total
    :initform (error-missing-initform :total)
    :documentation "Total number of MPI_Requests allocated.")
   (array-ptr
    :reader array-ptr
    :initform nil
    :documentation "Pointer to array of MPI_Requests in foreign memory."))

  (:documentation "Container of MPI_Request types."))

(defmethod initialize-instance :after ((requests requests) &rest initargs)
  (declare (ignore initargs))

  (let ((ptr (cffi:foreign-alloc 'mpi-request
                                 :count (total requests))))
    (setf (slot-value requests 'array-ptr) ptr)
    (trivial-garbage:finalize requests (lambda ()
                                         (cffi:foreign-free ptr)))))

(defmethod reset-requests ((requests requests))
  (setf (slot-value requests 'count) 0))

(defmethod get-next-request ((requests requests))
  (let ((count (request-count requests)))

    (unless (< count (total requests))
      (error "Number of available MPI_Requests exceeded."))
    (incf (slot-value requests 'count))
    (cffi:mem-aptr (array-ptr requests) 'mpi-request count)))

(defmethod wait-all ((requests requests))
  (check-mpi (dqvm-wait-all (request-count requests) (array-ptr requests)))
  (reset-requests requests))
