;;;; src/distributed-qvm.lisp
;;;;
;;;; Author: Juan M. Bello-Rivas

(in-package #:dqvm2)

(defclass distributed-qvm (qvm:classical-memory-mixin)
  ((addresses
    :accessor addresses
    :initarg :addresses
    :initform (error-missing-initform :addresses)
    :type addresses
    :documentation "Address table.")
   (amplitudes
    :accessor amplitudes
    :initarg :amplitudes
    :type (or null (simple-array qvm:cflonum (*)))
    :documentation "The components of the (possibly permuted) wave function.")
   (scratch
    :accessor scratch
    :initarg :scratch
    :type (or null (simple-array qvm:cflonum (*)))
    :documentation "Temporary memory."))

  (:default-initargs
   :amplitudes nil
   :scratch nil)
  (:documentation "A distributed implementation of the Quantum Abstract Machine. A DQVM object keeps track of data owned by a single MPI rank."))

(defun make-distributed-qvm (&rest rest)
  "Convenience function to instantiate DISTRIBUTED-QVM objects."
  (make-instance 'distributed-qvm :addresses (apply #'make-addresses rest)))

(defmethod initialize-instance :after ((qvm distributed-qvm) &rest initargs)
  (declare (ignore initargs))

  (let ((allocation (make-instance 'qvm:c-allocation :length (number-of-addresses (addresses qvm)))))
    (dolist (slot '(amplitudes scratch))
      (multiple-value-bind (buf fin)
          (qvm:allocate-vector allocation)
        (setf (slot-value qvm slot) buf)
        (trivial-garbage:finalize qvm fin)))
    (reset-wavefunction qvm)))

(defmethod reset-wavefunction ((qvm distributed-qvm) &optional (address 0))
  "Initialize the wavefunction in QVM with a delta distribution concentrated at ADDRESS, which is the zero ket by default."
  (let ((local-offset (offset (addresses qvm) address)))
    (fill (amplitudes qvm) (qvm:cflonum 0))
    (when local-offset
      (setf (aref (amplitudes qvm) local-offset) (qvm:cflonum 1))))
  qvm)

(defmethod reset-wavefunction-debug ((qvm distributed-qvm))
  (loop :with addresses := (addresses qvm)
        :with amplitudes := (amplitudes qvm)
        :for offset :from 0 :below (number-of-addresses addresses)
        :for address := (get-address-by-offset addresses offset)
        :do (setf (aref amplitudes offset) (qvm:cflonum address))
        :finally (return qvm)))

(defmethod qvm:number-of-qubits ((qvm distributed-qvm))
  (number-of-qubits (addresses qvm)))

(defmethod rank ((qvm distributed-qvm))
  (rank (addresses qvm)))

(defmethod number-of-processes ((qvm distributed-qvm))
  (number-of-processes (addresses qvm)))

(defmethod print-object ((qvm distributed-qvm) stream)
  (let ((*print-readably* nil)
        (*print-pretty* nil))
    (print-unreadable-object (qvm stream :type t :identity t)
      (format stream "~@{~S ~S~^ ~}" :addresses (addresses qvm)
                                     :amplitudes (amplitudes qvm)))))

(defun qubit-permutation (instruction)
  "Return an association list representing the qubits we must transpose to execute INSTRUCTION."
  (check-type instruction quil:instruction)

  (loop :with transpositions := nil
        :for i :from 0
        ;; We reverse the arguments of INSTRUCTION to account for the
        ;; ordering of the standard gates.
        :for qubit :in (reverse (quil:application-arguments instruction))
        :unless (= i (quil:qubit-index qubit)) :do
          (pushnew (cons i (quil:qubit-index qubit)) transpositions)
        :finally (return (make-permutation transpositions))))

(defun transfer-amplitudes (fh qvm output)
  (let* ((addresses (addresses qvm))
         (width qvm::+octets-per-cflonum+)
         (writep (boolean-bit output)))
    (dotimes (i (number-of-addresses addresses))
      (check-mpi (dqvm-file-transfer fh writep (* width (get-address-by-offset addresses i))
                                     (static-vector-pointer (amplitudes qvm) :offset (* width i))
                                     width)))))

(defun transfer-wavefunction (qvm filename output)
  (let ((bytes (* qvm::+octets-per-cflonum+ (number-of-addresses (global-addresses (addresses qvm))))))
    (unless (with-open-mpi-file (fh filename :output output)
              (cffi:with-foreign-object (matches :int)
                (check-mpi (dqvm-file-check-size fh (boolean-bit output) bytes *standard-communicator* matches))
                (when (plusp (cffi:mem-ref matches :int))
                  (transfer-amplitudes fh qvm output)
                  t)))
      ;; All ranks rejected the size and closed the file, so callers can
      ;; handle this input error without abandoning an outstanding collective.
      (error "Wavefunction file ~S does not match the expected size (~D bytes)." filename bytes)))
  qvm)

(defmethod save-wavefunction ((qvm distributed-qvm) filename)
  "Collectively write real/imaginary pairs in logical address order to FILENAME."
  (transfer-wavefunction qvm filename t))

(defmethod load-wavefunction ((qvm distributed-qvm) filename)
  "Collectively restore the logical wavefunction from FILENAME."
  (transfer-wavefunction qvm filename nil))
