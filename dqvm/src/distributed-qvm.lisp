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
    :documentation "Temporary memory.")
   (blocks-per-chunk
    :reader blocks-per-chunk
    :initarg :blocks-per-chunk
    :initform *default-blocks-per-chunk*
    :type (integer 1))
   (workspace :accessor workspace :initform nil))

  (:default-initargs
   :amplitudes nil
   :scratch nil)
  (:documentation "A distributed implementation of the Quantum Abstract Machine. A DQVM object keeps track of data owned by a single MPI rank."))

(defun make-distributed-qvm (&rest args &key (blocks-per-chunk *default-blocks-per-chunk*) &allow-other-keys)
  "Convenience function to instantiate DISTRIBUTED-QVM objects."
  (check-type blocks-per-chunk (integer 1))
  (make-instance 'distributed-qvm :blocks-per-chunk blocks-per-chunk
                 :addresses (apply #'make-addresses (alexandria:remove-from-plist args ':blocks-per-chunk))))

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

(defun gate-permutation (qubits)
  ;; The final argument is the least significant bit of the gate matrix.
  (make-permutation (loop for i from 0 for q in (reverse qubits)
                          unless (= i q) collect (cons i q))))

(defun qubit-permutation (instruction)
  (gate-permutation (mapcar #'quil:qubit-index (quil:application-arguments instruction))))

(defun transfer-amplitudes (fh qvm output)
  (let* ((addresses (addresses qvm))
         (block (block-size addresses))
         (regular (* block (blocks-per-process addresses)))
         (width qvm::+octets-per-cflonum+)
         (writep (boolean-bit output))
         (buffer (cond ((and output (not (is-identity-permutation-p (permutation addresses))))
                        (redistribute-to-scratch qvm (inverse-permutation (permutation addresses))))
                       (t (amplitudes qvm)))))
    (flet ((extent (file-start local-start count max-count)
             ;; MPI counts bytes with an int. All ranks, including empty
             ;; tail ranks, must issue the same sequence of collectives.
             (let ((limit (floor #x7fffffff width)))
               (loop for i from 0 below max-count by limit
                     for n = (min limit (max 0 (- count i)))
                     do (check-mpi
                         (dqvm-file-transfer fh writep (* width (+ file-start i))
                                             (static-vector-pointer buffer
                                              :offset (if (zerop n) 0 (* width (+ local-start i))))
                                             (* width n)))))))
      (extent (* (rank qvm) regular) 0 regular regular)
      (when (plusp (remainder-blocks addresses))
        (extent (+ (* (number-of-processes qvm) regular) (* (rank qvm) block))
                regular (- (length buffer) regular) block)))))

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
  (unless output (update-permutation nil (addresses qvm)))
  qvm)

(defmethod save-wavefunction ((qvm distributed-qvm) filename)
  "Collectively write real/imaginary pairs in logical address order to FILENAME."
  (transfer-wavefunction qvm filename t))

(defmethod load-wavefunction ((qvm distributed-qvm) filename)
  "Collectively restore the logical wavefunction from FILENAME."
  (transfer-wavefunction qvm filename nil))
