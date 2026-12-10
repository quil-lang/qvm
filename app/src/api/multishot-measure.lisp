;;;; api/multishot-measure.lisp
;;;;
;;;; Author: Robert Smith

(in-package #:qvm-app)

(defun qubits-in-range-p (qam qubits)
  "Are all qubits in the list QUBITS in range of the QAM?"
  (loop :with maxq := (1- (number-of-qubits qam))
        :for q :in (remove ':unused-qubit qubits)
        :always (<= 0 q maxq)))

(defun parallel-measure (qvm &optional qubits)
  "Measure the QUBITS of the QVM, returning the recorded bits in the same order. Each distinct qubit is read out once, subject to any readout noise of the QVM, so the bit recorded for a qubit doesn't depend on which other qubits are measured. Unused qubits are recorded as 0."
  (let* ((measured (remove-duplicates (remove ':unused-qubit qubits)))
         (bits
           (cond
             ;; Fast path: measure all of the qubits. MEASURE-ALL
             ;; applies the readout noise.
             ((= (qvm:number-of-qubits qvm) (length measured))
              (nth-value 1 (qvm:measure-all qvm)))
             ;; Slow path. Measure only some of the qubits.
             ;;
             ;; XXX: Debate whether we actually shouldn't just MEASURE-ALL
             ;; and take only some of the qubits. This would have
             ;; repercussions on a persistent QVM.
             (t
              (let ((bits (make-list (qvm:number-of-qubits qvm) :initial-element 0)))
                (dolist (q measured bits)
                  (setf (nth q bits)
                        (qvm::perturb-measured-bit qvm q (nth-value 1 (qvm:measure qvm q))))))))))
    (loop :for q :in qubits
          :collect (if (eql q ':unused-qubit) 0 (nth q bits)))))

(defun sample-measurements (qvm qubits num-trials)
  "Return a list of the bits recorded by NUM-TRIALS trials, each of which measures the QUBITS of the QVM in its present state as PARALLEL-MEASURE does.

The trials sample basis states from the probability distribution of the state. If the state is a persistent wavefunction, then it's left as the last trial that measured it leaves it, which is how PARALLEL-MEASURE leaves it, even if the trials are cut short."
  (let* ((measured (remove-duplicates (remove ':unused-qubit qubits)))
         ;; Where the bit of each of the QUBITS is in BITS.
         (positions (mapcar (lambda (q) (position q measured)) qubits))
         (bits (make-array (length measured)))
         (state (qvm::state qvm))
         (results '())
         ;; The number of trials that have measured the state, and the
         ;; basis state that the last of them measured.
         (measurements 0)
         (outcome 0))
    (flet ((trial (sample)
             (qvm:check-deadline)
             (setf outcome sample)
             (incf measurements)
             (loop :for q :in measured
                   :for k :from 0
                   :do (setf (svref bits k)
                             (qvm::perturb-measured-bit qvm q (ldb (byte 1 q) outcome))))
             (push (loop :for k :in positions
                         :collect (if k (svref bits k) 0))
                   results)))
      (unwind-protect
           (if measured
               (qvm::map-sampled-basis-states #'trial state num-trials)
               (dotimes (i num-trials)
                 (trial 0)))
        (when (and **persistent-wavefunction** measured (plusp measurements))
          (cond
            ;; MEASURE-ALL collapses a pure state to the basis state
            ;; that it measures.
            ((and (typep state 'qvm:pure-state)
                  (= (qvm:number-of-qubits qvm) (length measured)))
             (qvm::collapse-to-basis-state (qvm::amplitudes qvm) outcome))
            (t
             (qvm::force-measurements outcome
                                      (reduce #'logior measured :key (lambda (q) (ash 1 q)))
                                      state))))))
    (nreverse results)))

(defgeneric perform-multishot-measure (simulation-method quil num-qubits qubits num-trials relabeling)
  (:method (simulation-method quil num-qubits qubits num-trials relabeling)
    (api-method-not-implemented-error 'perform-multishot-measure)))

(defmethod perform-multishot-measure ((simulation-method (eql 'pure-state)) quil num-qubits qubits num-trials relabeling)
  (%perform-multishot-measure simulation-method quil num-qubits qubits num-trials relabeling))

(defmethod perform-multishot-measure ((simulation-method (eql 'full-density-matrix)) quil num-qubits qubits num-trials relabeling)
  (%perform-multishot-measure simulation-method quil num-qubits qubits num-trials relabeling))

(defun %perform-multishot-measure (simulation-method quil num-qubits qubits num-trials relabeling)
  (check-type quil quil:parsed-program)
  (check-type num-qubits (integer 0))
  (check-type num-trials (integer 0))
  (check-type qubits alexandria:proper-list)
  (check-type relabeling (or null (vector unsigned-byte)))
  (assert (every (alexandria:conjoin #'integerp (complement #'minusp)) qubits))

  (when (or (null qubits) (zerop num-trials))
    (return-from %perform-multishot-measure nil))

  ;; Relabel the qubits according to RELABELING. This is O(N^2), but N
  ;; will always be less than 40 or so.
  (when relabeling
    (setf qubits
          (loop :for qubit :in qubits
                :collect (or (position qubit relabeling) ':unused-qubit)))
    (setf num-qubits
          (max num-qubits
               (1+ (reduce #'max
                           (remove ':unused-qubit qubits)

                           ;; Specify initial value in case all qubits
                           ;; are unused. An initial value -1 is
                           ;; incremented to 0 by outer (1+ ...) call
                           :initial-value -1)))))

  (let ((qvm (make-appropriate-qvm simulation-method quil num-qubits nil nil))
        timing)
    ;; Check that we've asked for sensible qubits.
    (unless (qubits-in-range-p qvm qubits)
      (user-input-error "The provided qubits ~S to a multishot measure are out ~
                         of range for the given QVM, which only has ~D qubit~:P."
                        qubits
                        (number-of-qubits qvm)))
    ;; Make the initial state.
    (qvm:load-program qvm quil)
    (format-log "Computing ~D-qubit state for multishot/measure on ~A."
                num-qubits
                (class-name (class-of qvm)))
    (with-timing (timing)
      (qvm:run qvm))
    (format-log "Finished state computation in ~D ms." timing)
    (format-log "Doing ~D ~D-qubit measurements." num-trials (length qubits))
    (prog1
        (with-timing (timing)
          (sample-measurements qvm qubits num-trials))
      (format-log "Done measuring in ~D ms." timing))))
