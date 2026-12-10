;;;; depolarizing-noise.lisp
;;;;
;;;; Author: Robert Smith

(in-package #:qvm)

;;; Parametric depolarizing noise is provided by a mixin, which works
;;; for any QVM with an ADD-DEPOLARIZING-NOISE method. Pure-state and
;;; stabilizer QVMs apply the noise stochastically, while density
;;; matrix QVMs apply it exactly.

(defclass depolarizing-noise-mixin ()
  ((probability-gate-x
    :initarg :x
    :accessor probability-gate-x
    :documentation "Probability of a Pauli X gate happening after a gate application or reset.")
   (probability-gate-y
    :initarg :y
    :accessor probability-gate-y
    :documentation "Probability of a Pauli Y gate happening after a gate application or reset.")
   (probability-gate-z
    :initarg :z
    :accessor probability-gate-z
    :documentation "Probability of a Pauli Z gate happening after a gate application or reset.")
   (probability-measure-x
    :initarg :measure-x
    :accessor probability-measure-x
    :documentation "Probability of a Pauli X gate happening before a measurement.")
   (probability-measure-y
    :initarg :measure-y
    :accessor probability-measure-y
    :documentation "Probability of a Pauli Y gate happening before a measurement.")
   (probability-measure-z
    :initarg :measure-z
    :accessor probability-measure-z
    :documentation "Probability of a Pauli Z gate happening before a measurement."))
  (:documentation "A mixin for quantum virtual machines with parametric depolarizing noise.")
  (:default-initargs :x 0.0d0
                     :y 0.0d0
                     :z 0.0d0
                     :measure-x 0.0d0
                     :measure-y 0.0d0
                     :measure-z 0.0d0))

(defgeneric add-depolarizing-noise (qvm qubits px py pz)
  (:documentation
   "Apply depolarizing noise to the list QUBITS of the QVM with the following probabilities:

    * Probability of an X-gate PX,
    * Probability of a Y-gate PY, and
    * Probability of a Z-gate PZ.

It should be that PX + PY + PZ <= 1.")
  (:method ((qvm pure-state-qvm) qubits px py pz)
    (assert (<= (+ px py pz) 1))
    (let ((X (quil:gate-definition-to-gate (quil:lookup-standard-gate "X")))
          (Y (quil:gate-definition-to-gate (quil:lookup-standard-gate "Y")))
          (Z (quil:gate-definition-to-gate (quil:lookup-standard-gate "Z")))
          (sum (+ px py pz)))
      (probabilistically sum
        (setf px (/ px sum)
              py (/ py sum)
              pz (/ pz sum))
        (let ((r (random 1.0d0))
              (pure-state (state qvm)))
          (when (< r px)
            (apply-gate-to-state X pure-state qubits)
            (return-from add-depolarizing-noise))
          (decf r px)
          (when (< r py)
            (apply-gate-to-state Y pure-state qubits)
            (return-from add-depolarizing-noise))
          (decf r py)
          (when (< r pz)
            (apply-gate-to-state Z pure-state qubits)
            (return-from add-depolarizing-noise))))))

  (:method ((qvm stabilizer-qvm) qubits px py pz)
    (flet ((apply-pauli (name)
             (apply (compile-clifford (standard-gate-clifford name))
                    (stabilizer-qvm-tableau qvm)
                    qubits)))
      (assert (<= (+ px py pz) 1))
      (let ((sum (+ px py pz)))
        (probabilistically sum
          (setf px (/ px sum)
                py (/ py sum)
                pz (/ pz sum))
          (let ((r (random 1.0d0)))
            (when (< r px)
              (apply-pauli "X")
              (return-from add-depolarizing-noise))
            (decf r px)
            (when (< r py)
              (apply-pauli "Y")
              (return-from add-depolarizing-noise))
            (decf r py)
            (when (< r pz)
              (apply-pauli "Z")
              (return-from add-depolarizing-noise)))))))

  (:method ((qvm density-qvm) qubits px py pz)
    ;; A density matrix represents the whole mixture of outcomes, so
    ;; apply the Pauli channel to each qubit.
    (assert (<= (+ px py pz) 1))
    (unless (zerop (+ px py pz))
      (let ((channel (cached-noise-channels
                      (pauli-channel-cache qvm) ':pauli (list px py pz)
                      (lambda ()
                        (convert-to-kraus-list (make-pauli-noise-map (float px 1d0)
                                                                    (float py 1d0)
                                                                    (float pz 1d0))
                                               (state qvm))))))
        (dolist (q qubits)
          (apply-gate-to-state channel (state qvm) (list q)))))))

;;; Noise gets added to only the qubits being changed.
(defmethod transition :after ((qvm depolarizing-noise-mixin) (instr quil:application))
  (dolist (arg (quil:application-arguments instr))
    (when (typep arg 'quil:qubit)
      (let ((instr-qubits (quil:qubit-index arg)))
        (add-depolarizing-noise qvm (list instr-qubits)
                                (probability-gate-x qvm)
                                (probability-gate-y qvm)
                                (probability-gate-z qvm))))))

;;; Noise gets added to every qubit after a RESET.
(defmethod transition :after ((qvm depolarizing-noise-mixin) (instr quil:reset))
  (declare (ignore instr))
  (dotimes (q (number-of-qubits qvm))
    (add-depolarizing-noise qvm (list q)
                            (probability-gate-x qvm)
                            (probability-gate-y qvm)
                            (probability-gate-z qvm))))

;;; Noise gets added to only the qubit being measured, before
;;; measurement occurs.
(defmethod transition :before ((qvm depolarizing-noise-mixin) (instr quil:measurement))
  (let ((q (quil:qubit-index (quil:measurement-qubit instr))))
    (add-depolarizing-noise qvm (list q)
                            (probability-measure-x qvm)
                            (probability-measure-y qvm)
                            (probability-measure-z qvm))))

;;; Don't compile things for QVMs with depolarizing noise.
(defmethod compile-loaded-program ((qvm depolarizing-noise-mixin))
  qvm)

(defclass depolarizing-qvm (depolarizing-noise-mixin pure-state-qvm)
  ()
  (:documentation "A quantum virtual machine with parametric depolarizing noise."))

(defclass depolarizing-stabilizer-qvm (depolarizing-noise-mixin stabilizer-qvm)
  ()
  (:documentation "A stabilizer quantum virtual machine with parametric depolarizing noise."))

(defclass depolarizing-density-qvm (depolarizing-noise-mixin density-qvm)
  ()
  (:documentation "A density matrix quantum virtual machine with parametric depolarizing noise, which is applied exactly rather than stochastically."))