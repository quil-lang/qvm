;;;; basic-noise-qvm.lisp
;;;;
;;;; Author: Sophia Ponte

(in-package #:qvm)

;;; Implements a QVM that simulates T1, T2, T-PHI, READOUT, and/or DEPOLARIZATION noise
;;; after every instruction in a program.

(deftype valid-noise-value () `(real (0.0d0) *))

;;; The BASIC-NOISE-QVM supports a qubit-level noise model, intended
;;; to approximate the qubit noise on a QPU. The BASIC-NOISE-QVM
;;; allows the specification of amplitude damping, dephasing,
;;; depolarization, and readout noise for each qubit. During the
;;; BASIC-NOISE-QVM's TRANSITION, after each instruction is applied,
;;; qubit-level noise in the form of kraus operators is applied to the
;;; state.

;;; The BASIC-NOISE-QVM supports both PURE-STATEs and
;;; DENSITY-MATRIX-STATEs. For a PURE-STATE state, the BASIC-NOISE-QVM
;;; stochastically applies kraus operators by selecting one at
;;; random. Instead, if the BASIC-NOISE-QVM uses a
;;; DENSITY-MATRIX-STATE, the kraus operators are converted to
;;; superoperators before they are applied to the density matrix.

;;; Example: Assume we want to simulate depolarizing noise on both
;;; qubits of a 2 qubit qvm. We can start by defining a
;;; BASIC-NOISE-QVM:
;;;
;;; (make-instance 'basic-noise-qvm :number-of-qubits 2 :avg-gate-time time)
;;;
;;; and then setting depolarization values for each of the qubits.
;;;
;;; (setf (qubit-depolarization qvm 0) depolarization-prob-q0)
;;; (setf (qubit-depolarization qvm 1) depolarization-prob-q1)
;;;
;;; If we later wanted to add T1 noise, we can continue by doing the following:
;;;
;;; (setf (qubit-t1 qvm 0) t1-for-q0)
;;; (setf (qubit-t1 qvm 1) t1-for-q1)
;;;
;;; Now, when QVM runs a program, after each instruction the QVM
;;; generates the kraus operators for each type of noise defined (in
;;; this case: depolarizing and t1) and applies them to the state.
(defclass basic-noise-qvm (base-qvm)
  ((t1-vals
    :initarg :t1-vals
    :accessor t1-vals
    :documentation "Hash table of qubit idx to T1 value for each qubit to simulate")
   (t2-vals
    :initarg :t2-vals
    :accessor t2-vals
    :documentation "Hash table of qubit idx to T2 value for each qubit to simulate")
   (tphi-vals
    :initarg :tphi-vals
    :accessor tphi-vals
    :documentation "Hash table of qubit idx to TPHI value for each qubit to simulate.")
   (depolarization-ops
    :initarg :depolarization-ops
    :accessor depolarization-ops
    :documentation "A hash table of qubit to depolarization operators, representing gate application noise. Gate over-rotations and under-rotations average out to the depolarizing channel.")
   (thermal-channel-cache
    :reader thermal-channel-cache
    :initform (make-hash-table))
   (readout-povms
    :initarg :readout-povms
    :accessor readout-povms
    :documentation "A hash-table of qubit idx to a list of povms, representing the readout assignment probabilities (p(0|0) p(0|1) p(1|0) p(1|1)).")
   (avg-gate-time
    :initarg :avg-gate-time
    :reader avg-gate-time
    :documentation "To calculate the kraus operators for T1, T2, etc. noise, a gate time value is needed. Ideally, this gate time should be the duration of the gate preceding the application of the kraus noise. As an approximation, this value should represent the average gate time of the gates that will be run. After each gate, its qubits undergo the noise accumulated over this duration.")
   (elapsed-time
    :initarg :elapsed-time
    :accessor elapsed-time
    :documentation "The time elapsed since the program started running, which advances by AVG-GATE-TIME with each gate."))
  (:default-initargs
   :t1-vals (make-hash-table :test 'eql)
   :tphi-vals (make-hash-table :test 'eql)
   :t2-vals (make-hash-table :test 'eql)
   :depolarization-ops (make-hash-table :test 'eql)
   :readout-povms (make-hash-table :test 'eql)
   :avg-gate-time (error ":AVG-GATE-TIME is a required initarg to BASIC-NOISE-QVM")
   :elapsed-time 0.0d0)
  (:documentation "BASIC-NOISE-QVM is a QVM that supports a noise model defined by T1, T2, T-phi, depolarization probability, and readout fidelities on each qubit. At each instruction, damping, dephasing, and depolarizing noise is applied for the qubits involved in the instruction. If READOUT-POVMS are defined for a qubit, the readout noise is applied after a MEASURE instruction on that qubit."))

(defmethod initialize-instance :after ((qvm basic-noise-qvm) &rest args)
  ;; If a BASIC-NOISE-QVM is initialized with T1-VALS, T2-VALS,
  ;; TPHI-VALS, DEPOLARIZATION-OPS, or READOUT-POVMs, check that they
  ;; are valid. If STATE is not specified, default to a PURE-STATE.
  (declare (ignore args))
  (let ((avg-gate-time (avg-gate-time qvm)))
    (check-type avg-gate-time (real 0)))
  (maphash #'%check-noise-entry (t1-vals qvm))
  (maphash #'%check-noise-entry (tphi-vals qvm))
  (maphash #'%check-noise-entry (t2-vals qvm))
  (maphash #'%check-depol-entry (depolarization-ops qvm))
  (maphash #'%check-povm-entry (readout-povms qvm))
  (when (or (not (slot-boundp qvm 'state))
            (null (slot-value qvm 'state)))
    (%set-state (make-pure-state (number-of-qubits qvm))
                qvm))
  (check-state-qubits qvm)
  ;; Let other state implementations provision workspace for noisy evolution.
  (when (or (plusp (hash-table-count (t1-vals qvm)))
            (plusp (hash-table-count (t2-vals qvm)))
            (plusp (hash-table-count (tphi-vals qvm)))
            (plusp (hash-table-count (depolarization-ops qvm)))
            (plusp (hash-table-count (superoperator-definitions qvm))))
    (check-allocate-computation-space (state qvm))))

(defun %check-depol-entry (qubit kraus-map)
  "Check that a key value pair in the DEPOLARIZATION-OPS slot is valid. The QUBIT must be a non-negative integer, and the KRAUS-MAP must be a valid kraus map."
  (check-type qubit nat-tuple-element)
  (validated-kraus-entry kraus-map))

(defun %check-noise-entry (qubit noise-val)
  "Check that a key value pair in T1-VALS, T2-VALS, or TPHI-VALS is valid. The QUBIT must be a NON-NEGATIVE INTEGER, and the NOISE-VAL must be of VALID-NOISE-VALUE type for T1-VALS, T2-VALS, and TPHI-VALS."
  (check-type qubit nat-tuple-element)
  (check-type noise-val valid-noise-value))

(defun %check-povm-entry (qubit povm)
  "Check that a key value pair in READOUT-POVMS is valid. The QUBIT must be a NON-NEGATIVE INTEGER, and the POVM must be a correctly formatted POVM."
  (check-type qubit nat-tuple-element)
  (check-povm povm))

(defun (setf qubit-t1) (t1 qvm qubit)
  "Evaluate that T1 is valid, and save it for the specified QUBIT in the QVM."
  (check-type t1 valid-noise-value)
  (check-allocate-computation-space(state qvm))
  (setf (gethash qubit (t1-vals qvm)) t1))

(defun (setf qubit-t2) (t2 qvm qubit)
  "Evaluate that T2 is valid and save it for the specified QUBIT in the QVM."
  (check-type t2 valid-noise-value)
  (check-allocate-computation-space (state qvm))
  (setf (gethash qubit (t2-vals qvm)) t2))

(defun (setf qubit-tphi) (tphi qvm qubit)
  "Evaluate that TPHI is valid and save it for the specified QUBIT in the QVM."
  (check-type tphi valid-noise-value)
  (check-allocate-computation-space (state qvm))
  (setf (gethash qubit (tphi-vals qvm)) tphi))

(defun (setf qubit-depolarization) (depolarization-probability qvm qubit)
  "Save the DEPOLARIZATION-PROBABILITY for QUBIT. The depolarizing channel represents the average gate over-rotation/under-rotation noise. It is specified by DEPOLARIZATION-PROBABILITY, which is the probability of overrotation/underrotation for the given QUBIT. A probability of zero removes the depolarizing noise from QUBIT."
  (check-type depolarization-probability (real 0 1))
  (cond
    ((zerop depolarization-probability)
     (remhash qubit (depolarization-ops qvm)))
    (t
     (check-allocate-computation-space (state qvm))
     (let ((kraus-ops (depolarizing-kraus-map depolarization-probability)))
       (validated-kraus-entry kraus-ops (state qvm))
       (setf (gethash qubit (depolarization-ops qvm)) kraus-ops))))
  depolarization-probability)

(defun (setf qubit-fro) (fro qvm qubit)
  "Save the readout POVMs for the FRO on the specified QUBIT on the QVM. The FRO is assumed to be the average readout fidelity (avg of p(1|1) and p(0|0)) so as an approximation, we set p(0|0) = p(1|1) = fR0 in the READOUT-POVMS assignment probabilities."
  (check-type fro (real 0 1))
  (let* ((p (float fro 1.0d0))
         (povm (list p (- 1.0d0 p) (- 1.0d0 p) p)))
    (check-povm povm)
    (setf (gethash qubit (readout-povms qvm)) povm))
  fro)

(defmethod run :before ((qvm basic-noise-qvm))
  ;; Before running a new program on the BASIC-NOISE-QVM, reset the
  ;; ELAPSED-TIME to 0.
  (setf (elapsed-time qvm) 0.0d0))

(defmethod transition :after ((qvm basic-noise-qvm) (instr quil:gate-application))
  ;; Each qubit that INSTR acts on undergoes amplitude damping,
  ;; dephasing, and depolarization over the duration of the gate,
  ;; AVG-GATE-TIME. These are independent single-qubit channels, so
  ;; they are applied to each qubit separately (channels on distinct
  ;; qubits commute), and a qubit without a noise parameter isn't
  ;; subject to that kind of noise.
  (let ((duration (avg-gate-time qvm)))
    (dolist (q (mapcar #'quil:qubit-index (quil:application-arguments instr)))
      (let ((t1 (gethash q (t1-vals qvm)))
            (t2 (gethash q (t2-vals qvm)))
            (tphi (gethash q (tphi-vals qvm)))
            (depol (gethash q (depolarization-ops qvm)))
            (qubits (list q)))
        (when (or t1 t2 tphi)
          (dolist (channel (cached-noise-channels
                            (thermal-channel-cache qvm) q (list t1 t2 tphi duration)
                            (lambda ()
                              (loop :for ops :in (list (and t1 (damping-kraus-map t1 duration))
                                                       (calculate-dephasing-map tphi t1 t2 duration))
                                    :when ops :collect (convert-to-kraus-list ops (state qvm))))))
            (apply-gate-to-state channel (state qvm) qubits)))
        (when depol
          (apply-gate-to-state (convert-to-kraus-list depol (state qvm)) (state qvm) qubits))))
    (incf (elapsed-time qvm) duration)))

(defmethod transition :around ((qvm basic-noise-qvm) (instr quil:measurement))
  (let ((ret-qvm (call-next-method)))
    (apply-classical-readout-noise ret-qvm instr)
    ret-qvm))

(defun calculate-dephasing-map (qubit-tphi qubit-t1 qubit-t2 duration)
  "Build the Kraus map for the pure dephasing that a qubit undergoes over DURATION, or return NIL if it undergoes none. If QUBIT-TPHI is not null, it is the pure dephasing time. Otherwise, the pure dephasing time is calculated from QUBIT-T1 and QUBIT-T2 (see TPHI). If QUBIT-T1 is null, the qubit doesn't relax, so its pure dephasing time is QUBIT-T2."
  (let ((tphi (cond
                (qubit-tphi qubit-tphi)
                ((and qubit-t1 qubit-t2) (tphi qubit-t1 qubit-t2))
                (t qubit-t2))))
    (and tphi (dephasing-kraus-map tphi duration))))

(defun tphi (t1 t2)
  "Calculate the pure dephasing time T-PHI from the relaxation time T1 and the coherence time T2, which are related by

    1/T2 = 1/(2*T1) + 1/T-PHI.

T2 is upper bounded by 2*T1. If T2 = 2*T1, then there is no pure dephasing, and NIL is returned."
  (check-type t1 valid-noise-value)
  (check-type t2 valid-noise-value)
  (assert (<= t2 (* 2 t1))
          (t1 t2)
          "T2 must be upper bounded by 2*T1")
  (if (= t2 (* 2 t1))
      nil
      (/ (* 2.0d0 t1 t2)
         (- (* 2.0d0 t1) t2))))

(defun damping-kraus-map (t1 duration)
  "Given a value for T1 and a DURATION, generates the kraus operators corresponding to the amplitude damping noise that occurs over DURATION."
  (let* ((prob (- 1.0d0 (exp (- (/ (float duration 1.0d0) t1)))))
         (k0 (magicl:from-list (list 0.0d0 0.0d0 (sqrt prob) 0.0d0)
                               '(2 2)
                               :type '(complex double-float)
                               :input-layout :column-major))
         (k1 (magicl:from-list (list 1.0d0 0.0d0 0.0d0  (sqrt (- 1.0d0 prob)))
                               '(2 2)
                               :type '(complex double-float)
                               :input-layout :column-major)))
    (list k0 k1)))

(defun dephasing-kraus-map (t-phi duration)
  "Given a value for T-PHI (pure dephasing time) and a DURATION, calculates the kraus operators corresponding to the dephasing noise that occurs over DURATION. A Z error happens with probability (1 - exp(-DURATION/T-PHI))/2, so that the off-diagonal elements of the density matrix decay by a factor of exp(-DURATION/T-PHI)."
  (let ((prob-z (/ (- 1.0d0 (exp (- (/ (float duration 1.0d0) t-phi)))) 2)))
    (generate-kraus-ops '("I" "Z") (list (sqrt (- 1.0d0 prob-z)) (sqrt prob-z)))))

(defun depolarizing-kraus-map (prob)
  "Given a probability of depolarization PROB, calculate the kraus operation elements for the depolarizing channel."
  (assert (<= 0 prob 1) (prob) "DEPOLARIZATION-PROBABILITY must be between 0 and 1")
  (let* ((prob (float prob 1.0d0))
         (pk0 (sqrt (- 1.0d0 (* 0.75d0 prob))))
         (pkn (sqrt (/ prob 4)))
         (base-matrices '("I" "X" "Y" "Z"))
         (probs (list pk0 pkn pkn pkn)))
    (generate-kraus-ops base-matrices probs)))

(defun kraus-kron (k1s k2s)
  "Calculate the tensor product of two kraus maps K1S and K2S by tensoring their elems. If one of the kraus maps is NIL, tensor the other with the identity matrix."
  (let ((identity-matrix (magicl:eye 2 :type '(complex double-float))))
    (cond ((endp k1s) (loop :for k :in k2s
                            :collect (magicl:kron identity-matrix k)))
          ((endp k2s) (loop :for k :in k1s
                            :collect (magicl:kron k identity-matrix)))
          (t  (loop :for k1 :in k1s
                    :append (loop :for k2 :in k2s
                                  :collect (magicl:kron k1 k2)))))))

(defun generate-kraus-ops (standard-matrices probs)
  "Builds a list of kraus operators from the base matrices in STANDARD-MATRICES, each scaled by a corresponding probability in PROBS."
  (loop :for mat :in standard-matrices
        :for prob :in probs
        :collect (magicl:scale (quil:gate-matrix
                                (quil:gate-definition-to-gate
                                 (quil:lookup-standard-gate mat)))
                               prob)))

(defmethod apply-classical-readout-noise ((qvm basic-noise-qvm) (instr quil:measure))
  ;; Apply the classical readout noise to the state of an BASIC-NOISE-QVM.
  (%corrupt-qvm-memory-with-povm qvm instr (readout-povms qvm)))

(defmethod qubit-readout-povm ((qvm basic-noise-qvm) qubit)
  (gethash qubit (readout-povms qvm)))

(defmethod apply-classical-readout-noise ((qvm basic-noise-qvm) (instr compiled-measurement))
  (apply-classical-readout-noise qvm (source-instruction instr)))

(defmethod apply-classical-readout-noise ((qvm basic-noise-qvm) (instr quil:measure-discard))
  (declare (ignore qvm instr))
  nil)

(defmethod measure-all-state ((state pure-state) (qvm basic-noise-qvm))
  (declare (ignore qvm))
  (multiple-value-bind (qvm-ret measured-bits)
      (call-next-method)
    (values
     qvm-ret
     (perturb-measured-bits qvm-ret measured-bits (readout-povms qvm)))))

(defmethod measure-all-state ((state density-matrix-state) (qvm basic-noise-qvm))
  (multiple-value-bind (qvm-ret measured-bits)
      (naive-measure-all qvm)
    (values
     qvm-ret
     (perturb-measured-bits qvm-ret measured-bits (readout-povms qvm)))))
