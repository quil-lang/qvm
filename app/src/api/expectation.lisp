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
             (setf workspace (qvm:copy-wavefunction (qvm::amplitudes qvm) workspace))
             (pure-state-expectation qvm op workspace)))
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
      (with-timeout
          (qvm:run qvm)))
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
  (destructuring-bind (rows cols) (array-dimensions (qvm::matrix-view (qvm::state qvm)))
    ;; The amplitudes of the QVM are the row-major vectorization of
    ;; ρ, which MAGICL:FROM-ARRAY reads as ρ itself.
    (let ((op-matrix (quil:parsed-program-to-logical-matrix op))
          (density-matrix (magicl:from-array (qvm::amplitudes qvm)
                                             (list rows cols)
                                             :type '(complex double-float)
                                             :input-layout :row-major)))
      (reduce #'+ (magicl:diag
                   (quil::matrix-rescale-and-multiply op-matrix density-matrix))))))
