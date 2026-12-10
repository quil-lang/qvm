;;;; src/measurement.lisp
;;;;
;;;; Author: Juan M. Bello-Rivas
;;;;         Robert Smith

(in-package #:dqvm2)

(defmethod measure ((qvm distributed-qvm) q)
  (check-type q qvm::nat-tuple-element)
  (assert (< q (number-of-qubits qvm)) (qvm q)
          "Trying to measure qubit ~D on a QVM with only ~D qubit~:P."
          q
          (qvm:number-of-qubits qvm))
  (let* ((excited-probability (wavefunction-excited-state-probability (addresses qvm) (amplitudes qvm) q))
         (cbit (bcast (boolean-bit (and (zerop (rank qvm))
                                        (< (mt19937:random 1.0d0) excited-probability))))))

    ;; Force the non-deterministic measurement.
    (force-measurement cbit q qvm excited-probability)

    ;; Return the qvm.
    (values qvm cbit)))

(defun wavefunction-excited-state-probability (addresses amplitudes q)
  (flet ((parallel-reduction ()
           "Aggregate probabilities in parallel."
           (qvm:psum-dotimes (offset (number-of-addresses addresses))
             (if (logbitp q (get-address-by-offset addresses offset))
                 (qvm:probability (aref amplitudes offset))
                 (qvm:flonum 0)))))

    ;; cl-mpi's array reductions select the datatype by width, not by
    ;; numeric type. Summing double-float bit patterns as integers is wrong.
    (cffi:with-foreign-object (total :double)
      (check-mpi (dqvm-sum-probability (coerce (parallel-reduction) 'double-float)
                                       total *standard-communicator*))
      (qvm:flonum (cffi:mem-ref total :double)))))

(defun force-measurement (measured-value qubit qvm excited-probability)
  (let* ((wavefunction (amplitudes qvm))
         (annihilated-state (- 1 measured-value))
         (inv-norm (if (zerop annihilated-state)
                       (/ (sqrt excited-probability))
                       (/ (sqrt (- (qvm:flonum 1) excited-probability)))))
         (addresses (addresses qvm)))

    (qvm:pdotimes (offset (number-of-addresses addresses))
      (let ((address (get-address-by-offset addresses offset)))
        (setf (aref wavefunction offset)
              (if (= annihilated-state (ldb (byte 1 qubit) address))
                  (qvm:cflonum 0)
                  (* inv-norm (aref wavefunction offset)))))))

  qvm)
