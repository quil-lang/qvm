;;;; src/transition.lisp
;;;;
;;;; Author: Robert Smith

(in-package #:qvm)

;;;; Transition of the QVM state as a QAM.
;;;
;;; Some of these TRANSITION methods specialize on
;;; CLASSICAL-MEMORY-MIXIN, if there's no need to have quantum bits
;;; participate.

(define-condition invalid-instruction-encountered (error)
  ((instruction :initarg :instruction
                :reader invalid-instruction)
   (reason :initarg :because
           :reader invalid-reason))
  (:default-initargs :because nil)
  (:documentation "An error raised when a gate is invoked incorrectly.")
  (:report (lambda (condition stream)
             (format stream "Encountered the invalid instruction~2%    ")
             (quil:print-instruction (invalid-instruction condition) stream)
             (alexandria:when-let ((reason (invalid-reason condition)))
               (format stream "~2%which could not be executed because ~A" reason)))))

(defgeneric transition (qvm instr)
  (:documentation "Execute the instruction INSTR on the QVM. (When RUN reaches a chain of consecutive measurements on a PURE-STATE-QVM, it executes the whole chain with one transition. See EXECUTE-MEASURE-CHAIN.)

Return just the resulting (possibly modified) QVM after executing INSTR. (Historical note: used to also return pc)"))

(defmethod transition :around (qvm instr)
  (cond
    ((not *transition-verbose*) (call-next-method))
    (t
     (let ((start (get-internal-real-time))
           gc-time bytes-alloc)
       (multiple-value-prog1 (measuring-gc (gc-time bytes-alloc) (call-next-method))
         (format *trace-output* "~&; Transition ~A took ~D ms (gc: ~D ms; alloc: ~D bytes)~%"
                 (with-output-to-string (s) (quil:print-instruction instr s))
                 (round (* (/ 1000 internal-time-units-per-second)
                           (- (get-internal-real-time) start)))
                 gc-time
                 bytes-alloc)
         (finish-output *trace-output*))))))

(defmethod transition (qvm (instr quil:unresolved-application))
  (error 'invalid-instruction-encountered
         :instruction instr
         :because (format nil "the operator ~A is not known"
                          (quil:operator-description-root-name
                           (quil:application-operator instr)))))

(defmethod transition ((qvm classical-memory-mixin) (instr quil:no-operation))
  (declare (ignore instr))
  (incf (pc qvm))
  qvm)

(defmethod transition ((qvm classical-memory-mixin) (instr quil:pragma))
  ;; Ignore the pragma. Warn only when we want verbose output.
  (when *transition-verbose*
    (warn "Ignoring PRAGMA: ~A" instr))
  (incf (pc qvm))
  qvm)

(defmethod transition ((qvm classical-memory-mixin) (instr quil:halt))
  (declare (ignore instr))
  (setf (pc qvm) nil)
  qvm)

(defmethod transition ((qvm base-qvm) (instr quil:reset))
  (declare (ignore instr))
  (set-to-zero-state (state qvm))
  (incf (pc qvm))
  qvm)

(defmethod transition ((qvm base-qvm) (instr quil:reset-qubit))
  (reset-qubit-of-state qvm (state qvm) (quil:qubit-index (quil:reset-qubit-target instr)))
  (incf (pc qvm))
  qvm)

(defgeneric reset-qubit-of-state (qvm state qubit)
  (:documentation "Reset QUBIT of the STATE of the QVM to |0>, leaving the other qubits alone.")
  (:method (qvm (state pure-state) qubit)
    ;; We have to be careful here. We can't just project out this
    ;; qubit, because that isn't ever something that could happen in
    ;; real life. Instead, we have to do a MEASURE+X gate
    ;; non-deterministically, which is one example of a physically
    ;; realizable process.
    (multiple-value-bind (measured-qvm measured-bit)
        (measure qvm qubit)
      ;; Conditionally do an X.
      (when (= 1 measured-bit)
        (apply-gate-to-state (load-time-value
                              (quil:gate-definition-to-gate
                               (quil:lookup-standard-gate "X"))
                              t)
                             (state measured-qvm)
                             (list qubit)))))
  (:method (qvm (state density-matrix-state) qubit)
    ;; A density matrix can represent the whole outcome of the reset,
    ;; namely the channel with Kraus operators |0><0| and |0><1|.
    (declare (ignore qvm))
    (apply-gate-to-state (load-time-value
                          (kraus-list
                           (list (single-kraus
                                  (make-instance 'quil:simple-gate
                                                 :name "RESET-0"
                                                 :matrix (magicl:from-list '(1 0 0 0) '(2 2)
                                                                           :type '(complex double-float))))
                                 (single-kraus
                                  (make-instance 'quil:simple-gate
                                                 :name "RESET-1"
                                                 :matrix (magicl:from-list '(0 1 0 0) '(2 2)
                                                                           :type '(complex double-float))))))
                          t)
                         state
                         (list qubit))))


;;;;;;;;;;;;;;;;;;;; JUMP, JUMP-WHEN, JUMP-UNLESS ;;;;;;;;;;;;;;;;;;;;

(defmethod transition ((qvm classical-memory-mixin) (instr quil:unconditional-jump))
  (setf (pc qvm) (quil:jump-label instr))
  qvm)

(defmethod transition ((qvm classical-memory-mixin) (instr quil:jump-when))
  (cond ((= 1 (dereference-mref qvm (quil:conditional-jump-address instr)))
         (setf (pc qvm) (quil:jump-label instr)))
        (t (incf (pc qvm))))
  qvm)

(defmethod transition ((qvm classical-memory-mixin) (instr quil:jump-unless))
  (cond ((zerop (dereference-mref qvm (quil:conditional-jump-address instr)))
         (setf (pc qvm) (quil:jump-label instr)))
        (t (incf (pc qvm))))
  qvm)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; MEASURE ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmethod transition ((qvm base-qvm) (instr quil:measure))
  (incf (pc qvm))
  (measure-and-store qvm
                     (quil:qubit-index (quil:measurement-qubit instr))
                     (quil:measure-address instr)))

(defmethod transition ((qvm base-qvm) (instr quil:measure-discard))
  (incf (pc qvm))
  (apply-measure-discard-to-state qvm (state qvm) instr)
  qvm)

;;; Measuring a qubit takes a pass over the state to compute the
;;; probabilities of its outcomes, and another to collapse the
;;; state. When RUN reaches a chain of consecutive measurements, as at
;;; the end of most programs, it executes the whole chain as one
;;; transition, which samples the outcomes of all of its measurements
;;; together and collapses the state once.
;;;
;;; This is equivalent to executing the measurements one at a time
;;; (only the random numbers drawn differ), because the outcomes of
;;; measurements in the computational basis have the same joint
;;; distribution and leave the same state whichever order they're
;;; made in. Since the chain is found at the pc, a program that jumps
;;; into the middle of a run of measurements executes the rest of
;;; the run. Executing instructions with TRANSITION, as when stepping
;;; through a program, measures one qubit at a time.

(defvar *measure-chain-qvm* nil
  "The QVM whose program RUN is executing, if its chains of measurements may be executed together.")

(defmethod run :around ((qvm pure-state-qvm))
  (if (measure-chains-p qvm)
      (let ((*measure-chain-qvm* qvm))
        (call-next-method))
      (call-next-method)))

(defun measure-chain-member-p (code k)
  "Is the instruction at position K of CODE one of two or more consecutive MEASURE and MEASURE-discard instructions?"
  (flet ((measurement-at-p (i)
           (and (< -1 i (length code))
                (typep (aref code i) '(or quil:measure quil:measure-discard)))))
    (and (measurement-at-p k)
         (or (measurement-at-p (1- k))
             (measurement-at-p (1+ k))))))

(defun measure-chain-length (qvm instr)
  "If the instruction INSTR at the pc of the QVM begins a chain of two or more consecutive MEASURE and MEASURE-discard instructions that may be executed together, return the length of the chain. Otherwise, return NIL."
  (when (eq qvm *measure-chain-qvm*)
    (let ((code (program qvm))
          (start (pc qvm))
          (num-qubits (number-of-qubits qvm)))
      (when (eq instr (aref code start))
        (let ((length (loop :for k :from start :below (length code)
                            :for isn := (aref code k)
                            :while (and (typep isn '(or quil:measure quil:measure-discard))
                                        (< (quil:qubit-index (quil:measurement-qubit isn))
                                           num-qubits))
                            :count t)))
          (and (<= 2 length) length))))))

(defun execute-measure-chain (qvm length)
  "Execute the chain of LENGTH measurements at the pc of the QVM, as if one after the other, by sampling the outcomes of all of the measurements together and collapsing the state once."
  (let* ((code (program qvm))
         (start (pc qvm))
         (outcome (sample-wavefunction-as-distribution-in-parallel-truly
                   (amplitudes qvm)
                   (random 1.0d0)))
         (mask 0)
         (executed 0))
    (unwind-protect
         (loop :for k :from start :below (+ start length)
               :for isn := (aref code k)
               :for q := (quil:qubit-index (quil:measurement-qubit isn))
               :do (setf mask (logior mask (ash 1 q)))
                   (incf executed)
                   (when (typep isn 'quil:measure)
                     (setf (dereference-mref qvm (quil:measure-address isn))
                           (ldb (byte 1 q) outcome))))
      ;; If storing a result failed, the instructions up to and
      ;; including that one have been executed, and their qubits
      ;; measured.
      (setf (pc qvm) (+ start executed))
      (unless (zerop mask)
        (force-measurements outcome mask (state qvm))))
    qvm))

(defmethod transition ((qvm pure-state-qvm) (instr quil:measure))
  (let ((length (measure-chain-length qvm instr)))
    (if length
        (execute-measure-chain qvm length)
        (call-next-method))))

(defmethod transition ((qvm pure-state-qvm) (instr quil:measure-discard))
  (let ((length (measure-chain-length qvm instr)))
    (if length
        (execute-measure-chain qvm length)
        (call-next-method))))

(defmethod transition ((qvm base-qvm) (instr measure-all))
  (multiple-value-bind (qvm state) (measure-all qvm)
    (loop :for (qubit . address) :in (measure-all-storage instr)
          :do (setf (dereference-mref qvm address) (nth qubit state)))
    (incf (pc qvm))
    qvm))

;;;;;;;;;;;;;;;;;;;;;;;;;;; Gate Application ;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; The word "force" here is borrowed from the functional programming
;;; world, where a promise or delayed expression may be "forced"
;;; (evaluated as if by applicative order evaluation) into a value.
(defun force-parameter (param qvm)
  "Force evaluation of an application parameter PARAM, with respect to
the specified QVM."
  (etypecase param
    (quil:constant
     (quil:constant-value param))
    (quil:delayed-expression
     (quil:constant-value
      (quil:evaluate-delayed-expression
       param
       (lambda (mref)
         (memory-ref qvm (quil:memory-ref-name mref) (quil:memory-ref-position mref))))))))

(defun check-gate-application-arity (instr gate qubits)
  "Signal an INVALID-INSTRUCTION-ENCOUNTERED error unless the gate application INSTR, which applies GATE, has as many qubits in the list QUBITS as GATE acts on."
  (let ((given-qubits (length qubits))
        (expected-qubits (1- (integer-length (quil:gate-dimension gate)))))
    (unless (= given-qubits expected-qubits)
      (error 'invalid-instruction-encountered
             :instruction instr
             :because (format nil "I attempted to apply the ~D-qubit gate to ~D qubit~:P"
                              expected-qubits
                              given-qubits)))))

;;; Interpreting a gate application on a pure state needs the qubits
;;; it acts on, as a NAT-TUPLE, and the plan for its operator, which
;;; can be kept as long as the application, its gate and its
;;; parameters stay the same. A QVM keeps the plans for the gate
;;; applications of its program itself: a QVM is used by one thread at
;;; a time, so that finding them takes no lock, however many QVMs run
;;; at once.

(defstruct (gate-application-plan (:constructor make-gate-application-plan
                                      (gate parameters parameter-values qubits operator-plan))
                                  (:copier nil)
                                  (:predicate nil))
  "What it takes to apply a gate application to a pure state: its QUBITS (a NAT-TUPLE), and the OPERATOR-PLAN of its operator if its parameters are constants, or else NIL. GATE, the list of PARAMETERS, and their constant PARAMETER-VALUES are those that the plan was made for. If the parameters aren't constant, MEMO may be a cons of the list of their values in the application's last execution, and the OPERATOR-PLAN for them."
  (gate nil :read-only t)
  (parameters nil :type list :read-only t)
  (parameter-values nil :type list :read-only t)
  (qubits nil :type nat-tuple :read-only t)
  (operator-plan nil :type (or null operator-plan) :read-only t)
  (memo nil :type list))

(defun program-gate-application-plans (qvm)
  "Return the vector of the GATE-APPLICATION-PLANs (or NILs) for the instructions of the program loaded into the QVM, by position, making a new one if another program was loaded since the last call."
  (let ((program (program qvm))
        (plans (gate-application-plans qvm)))
    (if (and plans (eq program (car plans)))
        (cdr plans)
        (cdr (setf (gate-application-plans qvm)
                   (cons program (make-array (length program) :initial-element nil)))))))

(defun gate-application-plan-current-p (plan instr gate)
  "Was the GATE-APPLICATION-PLAN PLAN made for the gate application INSTR as it is now, with the gate GATE?"
  (let ((parameters (quil:application-parameters instr))
        (arguments (quil:application-arguments instr))
        (qubits (gate-application-plan-qubits plan)))
    (and (eq gate (gate-application-plan-gate plan))
         (eq parameters (gate-application-plan-parameters plan))
         (or (null (gate-application-plan-operator-plan plan))
             (loop :for parameter :in parameters
                   :for value :in (gate-application-plan-parameter-values plan)
                   :always (and (quil:is-constant parameter)
                                (eql value (quil:constant-value parameter)))))
         (= (length arguments) (nat-tuple-cardinality qubits))
         ;; The tuple of qubits is in the opposite order.
         (loop :for argument :in arguments
               :for i :downfrom (1- (nat-tuple-cardinality qubits))
               :always (and (typep argument 'quil:qubit)
                            (= (quil:qubit-index argument) (nat-tuple-ref qubits i)))))))

(defun plan-gate-application (qvm instr gate)
  "Return a GATE-APPLICATION-PLAN for the gate application INSTR, which applies GATE, evaluating its parameters with respect to the QVM. If INSTR is the instruction at the QVM's program counter, the QVM keeps the plan."
  (let* ((program (program qvm))
         (pc (pc qvm))
         (plans (and (typep pc 'alexandria:array-index)
                     (< pc (length program))
                     (eq instr (aref program pc))
                     (program-gate-application-plans qvm)))
         (plan (and plans (svref plans pc))))
    (if (and plan (gate-application-plan-current-p plan instr gate))
        plan
        (let* ((parameters (quil:application-parameters instr))
               (parameter-values (mapcar (lambda (p) (force-parameter p qvm)) parameters))
               (qubits (mapcar #'quil:qubit-index (quil:application-arguments instr))))
          (check-gate-application-arity instr gate qubits)
          (let ((plan (make-gate-application-plan
                       gate
                       parameters
                       parameter-values
                       (apply #'nat-tuple qubits)
                       (and (every #'quil:is-constant parameters)
                            (gate-operator-plan gate parameter-values)))))
            (when plans
              (setf (svref plans pc) plan))
            plan)))))

(defun apply-gate-application-to-pure-state (qvm instr gate)
  "Apply the gate application INSTR, which applies the QUIL:GATE GATE, to the PURE-STATE of the QVM."
  (let* ((plan (plan-gate-application qvm instr gate))
         (operator-plan
           (or (gate-application-plan-operator-plan plan)
               ;; The parameters depend on classical memory. Their
               ;; values are often the same as the last time, as when
               ;; a program is run many times.
               (let ((parameter-values (mapcar (lambda (p) (force-parameter p qvm))
                                               (quil:application-parameters instr)))
                     (memo (gate-application-plan-memo plan)))
                 (if (and memo (every #'eql parameter-values (car memo)))
                     (cdr memo)
                     (let ((operator-plan (gate-operator-plan gate parameter-values)))
                       (setf (gate-application-plan-memo plan)
                             (cons parameter-values operator-plan))
                       operator-plan))))))
    (apply-operator-plan operator-plan
                         (state-elements (state qvm))
                         (gate-application-plan-qubits plan))))

(defmethod transition ((qvm base-qvm) (instr quil:gate-application))
  ;; Apply the GATE-APPLICATION INSTR to the QVM. This
  ;; GATE-APPLICATION can either be a superoperator if there are
  ;; SUPEROPERATOR-DEFINITIONS associated with the INSTR, or a QUIL
  ;; gate.
  (let ((gate (pull-teeth-to-get-a-gate instr)))
    (if (and (typep (state qvm) 'pure-state)
             (typep gate 'quil:gate)
             (zerop (hash-table-count (superoperator-definitions qvm))))
        (apply-gate-application-to-pure-state qvm instr gate)
        (let* ((params (mapcar #'(lambda (p) (force-parameter p qvm))
                               (quil:application-parameters instr)))
               (qubits (mapcar #'quil:qubit-index (quil:application-arguments instr)))
               ;; If there are SUPEROPERATOR-DEFINITIONS for INSTR,
               ;; apply those, else, apply the GATE. Superoperators are
               ;; defined for named gates, so they don't apply to gates
               ;; with modifiers like DAGGER.
               (operator (or (and (quil:plain-operator-p (quil:application-operator instr))
                                  (gethash (list (quil:application-operator-root-name instr) qubits)
                                           (superoperator-definitions qvm)))
                             gate)))
          (check-gate-application-arity instr gate qubits)
          (apply #'apply-gate-to-state operator (state qvm) qubits params))))
  (incf (pc qvm))
  qvm)

(defmethod transition ((qvm pure-state-qvm) (instr compiled-gate-application))
  ;; The instruction itself is a gate.
  (apply-gate-to-state instr (state qvm) nil)
  (incf (pc qvm))
  qvm)

(defmethod transition ((qvm pure-state-qvm) (instr compiled-measurement))
  (let ((bit (funcall (projector-operator instr) (amplitudes qvm)))
        (src (source-instruction instr)))
    (when (typep src 'quil:measure)
      (setf (dereference-mref qvm (quil:measure-address src)) bit)))
  (incf (pc qvm))
  qvm)
