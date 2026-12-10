;;;; src/transition.lisp
;;;;
;;;; Author: Juan M. Bello-Rivas
;;;;         Robert Smith

(in-package #:dqvm2)

(defmethod transition ((qvm distributed-qvm) (instr quil:gate-application))
  (format-log ':debug "Evaluating instruction ~/cl-quil.frontend:instruction-fmt/" instr)

  (apply-distributed-gate qvm instr)

  (incf (qvm::pc qvm))
  qvm)

(defmethod transition ((qvm distributed-qvm) (instr quil:halt))
  (declare (ignore instr))
  (setf (qvm::pc qvm) nil)
  qvm)

(defmethod transition ((qvm distributed-qvm) (instr quil:measure-discard))
  (incf (qvm::pc qvm))
  (multiple-value-bind (ret-qvm cbit)
      (measure qvm
               (quil:qubit-index (quil:measurement-qubit instr)))
    (when (zerop (mpi-comm-rank))
      (format-log :info "~A -> ~D" instr cbit))
    ret-qvm))

(defmethod transition ((qvm distributed-qvm) (instr quil:measure))
  (incf (qvm::pc qvm))
  (qvm::measure-and-store qvm (quil:qubit-index (quil:measurement-qubit instr))
                          (quil:measure-address instr)))

(defmethod transition ((qvm distributed-qvm) (instr quil:reset))
  (declare (ignore instr))
  (reset-wavefunction qvm)
  (incf (qvm::pc qvm))
  qvm)

(defmethod transition ((qvm distributed-qvm) (instr quil:reset-qubit))
  ;; See also: qvm/src/transition.lisp
  (let ((q (quil:qubit-index (quil:reset-qubit-target instr))))
    (multiple-value-bind (measured-qvm measured-bit)
        (measure qvm q)
      (when (= 1 measured-bit)
        (apply-distributed-gate qvm (quil:build-gate "X" nil q)))
      (setf (qvm::pc qvm) (1+ (qvm::pc measured-qvm)))
      qvm)))
