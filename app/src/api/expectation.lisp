;;;; api/expectation.lisp
;;;;
;;;; Author: Robert Smith

(in-package #:qvm-app)

(defgeneric perform-expectation (simulation-method state-prep operators num-qubits &key gate-noise measurement-noise)
  (:method (simulation-method state-prep operators num-qubits &key gate-noise measurement-noise)
    (declare (ignore gate-noise measurement-noise))
    (api-method-not-implemented-error 'perform-expectation)))


(defmethod perform-expectation ((simulation-method (eql 'full-density-matrix)) state-prep operators num-qubits &key gate-noise measurement-noise)
  "Let ρ be the density matrix resulting from STATE-PREP on the zero state. Then compute a list of real expectation values of the operators in OPERATORS, namely,

    tr(ρ O1), tr(ρ O2), ...    for Oi in OPERATORS.
"
  (%perform-expectation simulation-method #'mixed-state-expectation state-prep operators num-qubits gate-noise measurement-noise))

(defmethod perform-expectation ((simulation-method (eql 'pure-state)) state-prep operators num-qubits &key gate-noise measurement-noise)
  "Let F be the wavefunction resulting from STATE-PREP on the zero state. Then compute a list of real expectation values of the operators in OPERATORS, namely,

    <F| O1 |F>,  <F| O2 |F>,  ...    for Oi in OPERATORS.
"
  (let ((workspace nil))
    (flet ((expectation (qvm op)
             (let ((wavefunction (qvm::amplitudes qvm)))
               (multiple-value-bind (x y z)
                   (pauli-operator-masks op (1- (integer-length (length wavefunction))))
                 (cond
                   (x
                    (pure-state-pauli-expectation wavefunction x y z))
                   (t
                    (setf workspace (qvm:copy-wavefunction wavefunction workspace))
                    (pure-state-expectation qvm op workspace)))))))
      (%perform-expectation simulation-method #'expectation state-prep operators num-qubits gate-noise measurement-noise))))

(defun %perform-expectation (simulation-method expectation-op state-prep operators num-qubits gate-noise measurement-noise)
  "Prepare a state with the program STATE-PREP, and return a list of the expectation values in that state of the OPERATORS, which are programs. EXPECTATION-OP is a function of the QVM whose state has been prepared and an operator, which returns the expectation value of the operator without changing the state."
  (check-type state-prep quil:parsed-program)
  (dolist (o operators) (check-type o quil:parsed-program))
  (check-type num-qubits (integer 0))
  (check-type gate-noise (or null alexandria:proper-list))
  (check-type measurement-noise (or null alexandria:proper-list))
  (assert (and (or (null gate-noise)
                   (= 3 (length gate-noise)))
               (every #'realp gate-noise)))
  (assert (and (or (null measurement-noise)
                   (= 3 (length measurement-noise)))
               (every #'realp measurement-noise)))

  ;; If we have nothing to compute the expectation of, then return
  ;; nothing.
  (when (null operators)
    (format-log "No operators to compute expectation of. Returning NIL.")
    (return-from %perform-expectation '()))

  ;; Otherwise, go about business.
  (let ((qvm (make-appropriate-qvm simulation-method state-prep num-qubits gate-noise measurement-noise))
        timing)
    ;; Make the initial state.
    (qvm:load-program qvm state-prep)
    (format-log "Computing initial state for expectation value ~
                 computation on ~A"
                (class-name (class-of qvm)))
    (with-timing (timing)
      (qvm:run qvm))
    (format-log "Finished state prep in ~D ms." timing)
    ;; Compute the expectations of the operators.
    (loop :for i :from 1
          :for op :in operators
          :collect (let (expectation)
                     (format-log "Computing the expectation value of the ~:R operator." i)
                     (with-timing (timing)
                       (setf expectation (funcall expectation-op qvm op)))
                     (format-log "Computed ~:R expectation value in ~D ms." i timing)
                     (assert (< (abs (imagpart expectation)) 1e-14))
                     (unless (zerop (imagpart expectation))
                       (warn "Non-zero but acceptable imaginary part of expectation value: ~A" expectation))
                     (realpart expectation)))))

(defun pure-state-expectation (qvm op workspace)
  "Compute the expectation value <ψ|OP|ψ> of the operator OP, a program, in the pure state ψ of the QVM, without changing ψ. WORKSPACE must be a copy of the wavefunction of ψ, to which OP is applied."
  (flet ((inner-product (a b)
           (declare (type qvm::quantum-state a b))
           (loop :for ai :of-type qvm::cflonum :across a
                 :for bi :of-type qvm::cflonum :across b
                 :sum (* (conjugate ai) bi))))
    (let* ((num-qubits (qvm:number-of-qubits qvm))
           ;; The observable OP must be applied exactly, so don't
           ;; apply it with QVM, which may be noisy.
           (ideal-qvm (make-instance 'qvm:pure-state-qvm
                                     :number-of-qubits num-qubits
                                     :state (make-instance 'qvm:pure-state
                                                           :num-qubits num-qubits
                                                           :amplitudes workspace))))
      (qvm:load-program ideal-qvm op)
      (qvm:run ideal-qvm)
      (inner-product (qvm::amplitudes qvm) (qvm::amplitudes ideal-qvm)))))

(defun mixed-state-expectation (qvm op)
  "Computes tr(Q ρ) where Q is the Hermitian matrix corresponding to
the quil program OP, and ρ is the density matrix of the QVM."
  (let* ((rho (qvm::amplitudes qvm))
         (num-qubits (qvm::num-qubits (qvm::state qvm))))
    (multiple-value-bind (x y z) (pauli-operator-masks op num-qubits)
      (if x
          (density-matrix-pauli-expectation rho num-qubits x y z)
          (density-matrix-expectation rho num-qubits
                                      (quil:parsed-program-to-logical-matrix op))))))

;;; Pauli operators
;;;
;;; A Pauli operator P, a tensor product of the matrices I, X, Y and Z,
;;; has one nonzero entry in each column: it maps the basis state |j>
;;; to
;;;
;;;     i^|Y| (-1)^|j & (Y | Z)| |j ^ (X | Y)>,
;;;
;;; where X, Y and Z are the bit masks of the qubits on which it acts
;;; as those matrices, and |m| is the number of bits set in the mask
;;; m. Since P is Hermitian, the terms of the sums below for j and for
;;; j ^ (X | Y) are complex conjugates, so the sums only need half of
;;; their terms.

(defun pauli-gate-name (isn)
  "If the instruction ISN applies one of the standard gates I, X, Y and Z, without modifiers or parameters, to a qubit, return the name of the gate. Otherwise, return NIL."
  (and (typep isn 'quil:gate-application)
       (null (quil:application-parameters isn))
       (alexandria:length= 1 (quil:application-arguments isn))
       (typep (first (quil:application-arguments isn)) 'quil:qubit)
       (let ((gate (qvm::pull-teeth-to-get-a-gate isn)))
         (find-if (lambda (name)
                    (eq gate (quil:gate-definition-to-gate (quil:lookup-standard-gate name))))
                  '("I" "X" "Y" "Z")))))

(defun pauli-operator-masks (op num-qubits)
  "If the program OP consists only of applications of the gates I, X, Y and Z to distinct qubits below NUM-QUBITS, then it's a Pauli operator: return the bit masks of the qubits to which it applies X, Y and Z as three values. Otherwise, return NIL."
  (let ((x 0) (y 0) (z 0) (applied 0))
    (loop :for isn :across (quil:parsed-program-executable-code op)
          :for name := (pauli-gate-name isn)
          :for qubit := (and name (quil:qubit-index (first (quil:application-arguments isn))))
          :do (unless (and name
                           (< qubit num-qubits)
                           (not (logbitp qubit applied)))
                (return-from pauli-operator-masks nil))
              (setf applied (dpb 1 (byte 1 qubit) applied))
              (cond
                ((string= name "X") (setf x (dpb 1 (byte 1 qubit) x)))
                ((string= name "Y") (setf y (dpb 1 (byte 1 qubit) y)))
                ((string= name "Z") (setf z (dpb 1 (byte 1 qubit) z)))))
    (values x y z)))

(defun pauli-phase (y)
  "Return the real and imaginary parts of i^|Y| as two values."
  (ecase (mod (logcount y) 4)
    (0 (values 1.0d0 0.0d0))
    (1 (values 0.0d0 1.0d0))
    (2 (values -1.0d0 0.0d0))
    (3 (values 0.0d0 -1.0d0))))

(defun pure-state-pauli-expectation (wavefunction x y z)
  "Compute the expectation value <ψ|P|ψ> of the Pauli operator P with the bit masks X, Y and Z in the wavefunction ψ."
  (declare (type qvm::quantum-state wavefunction)
           (type qvm::amplitude-address x y z))
  (let ((flip (logior x y))
        (signs (logior y z)))
    (declare (type qvm::amplitude-address flip signs))
    (if (zerop flip)
        ;; <ψ|P|ψ> = Σ_j (-1)^|j & signs| |ψ_j|^2
        (qvm::psum-dotimes (j (length wavefunction))
          (let ((p (qvm:probability (aref wavefunction j))))
            (if (logbitp 0 (logcount (logand j signs))) (- p) p)))
        ;; <ψ|P|ψ> = Σ_j conj(ψ_{j^flip}) i^|y| (-1)^|j & signs| ψ_j,
        ;; summed over the j whose lowest bit in FLIP is clear, and
        ;; doubled.
        (multiple-value-bind (phase-re phase-im) (pauli-phase y)
          (declare (type qvm:flonum phase-re phase-im))
          (let ((f (1- (integer-length (logand flip (- flip))))))
            (* 2 (qvm::psum-dotimes (i (ash (length wavefunction) -1))
                   (let* ((j (qvm::inject-bit i f))
                          (a (aref wavefunction (logxor j flip)))
                          (b (aref wavefunction j))
                          ;; conj(a) b
                          (re (+ (* (realpart a) (realpart b)) (* (imagpart a) (imagpart b))))
                          (im (- (* (realpart a) (imagpart b)) (* (imagpart a) (realpart b))))
                          (term (- (* phase-re re) (* phase-im im))))
                     (declare (type qvm::amplitude-address j)
                              (type qvm:flonum re im term))
                     (if (logbitp 0 (logcount (logand j signs))) (- term) term)))))))))

(defun density-matrix-pauli-expectation (rho num-qubits x y z)
  "Compute the expectation value tr(P ρ) of the Pauli operator P with the bit masks X, Y and Z in the density matrix ρ of NUM-QUBITS qubits, whose row-major vectorization is RHO."
  (declare (type qvm::quantum-state rho)
           (type qvm::amplitude-address x y z))
  (let ((dim (expt 2 num-qubits))
        (flip (logior x y))
        (signs (logior y z)))
    (flet ((sign (j)
             (if (logbitp 0 (logcount (logand j signs))) -1 1)))
      (if (zerop flip)
          ;; tr(P ρ) = Σ_j (-1)^|j & signs| ρ_jj
          (loop :for j :below dim
                :sum (* (sign j) (realpart (aref rho (+ (* j dim) j)))))
          ;; tr(P ρ) = Σ_j i^|y| (-1)^|j & signs| ρ_{j,j^flip}, summed
          ;; over the j whose lowest bit in FLIP is clear, and doubled.
          (multiple-value-bind (phase-re phase-im) (pauli-phase y)
            (let ((f (1- (integer-length (logand flip (- flip))))))
              (* 2 (loop :for i :below (ash dim -1)
                         :for j := (qvm::inject-bit i f)
                         :for w := (aref rho (+ (* j dim) (logxor j flip)))
                         :sum (* (sign j) (- (* phase-re (realpart w))
                                             (* phase-im (imagpart w))))))))))))

(defun density-matrix-expectation (rho num-qubits matrix)
  "Compute the expectation value tr(O ρ) in the density matrix ρ of NUM-QUBITS qubits, whose row-major vectorization is RHO, of the operator O that the MAGICL matrix MATRIX represents on the lowest qubits."
  (let* ((op (qvm::magicl-matrix-to-quantum-operator matrix))
         (op-dim (array-dimension op 0))
         (dim (expt 2 num-qubits))
         (sum (qvm:cflonum 0)))
    (declare (type qvm::quantum-operator op)
             (type qvm::quantum-state rho)
             (type alexandria:non-negative-fixnum op-dim dim)
             (type qvm:cflonum sum))
    (unless (<= op-dim dim)
      (error "The operator acts on more qubits than the ~D of the state." num-qubits))
    ;; O acts as the identity on the higher qubits, so
    ;;
    ;;     tr(O ρ) = Σ_{h,a,b} O_ab ρ_{h+b,h+a},
    ;;
    ;; where h ranges over the multiples of OP-DIM.
    (loop :for h :of-type alexandria:non-negative-fixnum :from 0 :below dim :by op-dim
          :do (dotimes (a op-dim)
                (dotimes (b op-dim)
                  (incf sum (* (aref op a b)
                               (aref rho (+ (* (+ h b) dim) h a)))))))
    sum))
