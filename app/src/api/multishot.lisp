;;;; api/multishot.lisp
;;;;
;;;; Author: Robert Smith

(in-package #:qvm-app)

(defgeneric perform-multishot (simulation-method quil num-qubits addresses num-trials &key gate-noise measurement-noise)
  (:method (simulation-method quil num-qubits addresses num-trials &key gate-noise measurement-noise)
    (declare (ignore gate-noise measurement-noise))
    (api-method-not-implemented-error 'perform-multishot)))

(defmethod perform-multishot ((simulation-method (eql 'pure-state)) quil num-qubits addresses num-trials &key gate-noise measurement-noise)
  (%perform-multishot simulation-method quil num-qubits addresses num-trials gate-noise measurement-noise))

(defmethod perform-multishot ((simulation-method (eql 'full-density-matrix)) quil num-qubits addresses num-trials &key gate-noise measurement-noise)
  (%perform-multishot simulation-method quil num-qubits addresses num-trials gate-noise measurement-noise))

(defun valid-address-query-p (addresses)
  (cond
    ((not (hash-table-p addresses)) nil)
    (t
     (maphash (lambda (k v)
                (unless (and (stringp k)
                             (or (eq t v)
                                 (and (alexandria:proper-list-p v)
                                      (every #'integerp v)
                                      (notany #'minusp v))))
                  (return-from valid-address-query-p nil)))
              addresses)
     t)))

(defun collect-result-data (qvm addresses results)
  (maphash (lambda (name indexes)
             (cond
               ;; Give everything back.
               ((eq indexes t)
                (loop :with mv := (gethash name (qvm::classical-memories qvm))
                      :for idx :below (qvm::memory-view-length mv)
                      :collect (qvm:memory-ref qvm name idx) :into mem
                      :finally (push mem (gethash name results))))
               ;; Give only some things back.
               ((alexandria:proper-list-p indexes)
                (loop :for idx :in indexes
                      :collect (qvm:memory-ref qvm name idx) :into mem
                      :finally (push mem (gethash name results))))
               (t
                (error "Invalid multishot address query for memory named ~S." name))))
           addresses)
  results)

(defun terminal-measurements-start (code)
  "If the program CODE consists of instructions whose effects are deterministic, followed only by MEASURE and MEASURE-discard instructions (and possibly a final HALT), then return the position of the first of those measurements, or the end of the program if there are none. Otherwise, return NIL."
  (let* ((end (if (and (plusp (length code))
                       (typep (aref code (1- (length code))) 'quil:halt))
                  (1- (length code))
                  (length code)))
         (start (or (position-if (lambda (isn) (typep isn 'quil:measurement)) code :end end)
                    end)))
    (and (loop :for k :below start
               :always (typep (aref code k) '(or quil:gate-application
                                                 quil:unary-classical-instruction
                                                 quil:binary-classical-instruction
                                                 quil:trinary-classical-instruction
                                                 quil:pragma
                                                 quil:no-operation
                                                 quil:reset)))
         (loop :for k :from start :below end
               :always (typep (aref code k) '(or quil:measure quil:measure-discard)))
         start)))

(defun multishot-sampling-start (simulation-method qvm gate-noise measurement-noise)
  "If SAMPLE-MULTISHOT can run the trials of the program loaded into the QVM, return the position of the terminal measurements of the program, as TERMINAL-MEASUREMENTS-START does. Otherwise, return NIL.

It can if the QVM evolves and measures a pure state without noise, and the state isn't shared with other requests."
  (and (eq simulation-method 'pure-state)
       (null gate-noise)
       (null measurement-noise)
       (null **persistent-wavefunction**)
       (eq (class-of qvm) (find-class 'qvm:pure-state-qvm))
       (zerop (hash-table-count (qvm::superoperator-definitions qvm)))
       (terminal-measurements-start (qvm::program qvm))))

(defun sample-multishot (qvm start addresses num-trials results)
  "Run NUM-TRIALS trials of the program loaded into the QVM, whose instructions before the position START are deterministic and are followed only by measurements, and collect the memory ADDRESSES of each into RESULTS.

The instructions before START are run once, and the results of the measurements of each trial are sampled from the state that they leave."
  (let* ((code (qvm::program qvm))
         (measurements (loop :for k :from start :below (length code)
                             :for isn := (aref code k)
                             :when (typep isn 'quil:measure)
                               :collect isn)))
    (setf (qvm::program qvm) (subseq code 0 start))
    (qvm:run qvm)
    (let* (;; Every trial starts with the memory that the deterministic
           ;; instructions leave, which only the measurements change.
           (memories (remove-duplicates
                      (loop :for m :in measurements
                            :for view := (gethash (quil:memory-ref-name (quil:measure-address m))
                                                  (qvm::classical-memories qvm))
                            :when view
                              :collect (qvm::memory-view-root-classical-memory view))))
           (contents (mapcar (lambda (memory)
                               (coerce (qvm::slurp-memory memory) 'simple-vector))
                             memories)))
      (flet ((run-trial (outcome)
               (qvm:check-deadline)
               (loop :for memory :in memories
                     :for octets :in contents
                     :do (qvm::barf-memory octets (qvm::memory-pointer memory)))
               (dolist (m measurements)
                 (setf (qvm::dereference-mref qvm (quil:measure-address m))
                       (ldb (byte 1 (quil:qubit-index (quil:measurement-qubit m))) outcome)))
               (collect-result-data qvm addresses results)))
        (if measurements
            (qvm::map-sampled-basis-states #'run-trial (qvm::state qvm) num-trials)
            (dotimes (trial num-trials)
              (run-trial 0)))))))

(defun %perform-multishot (simulation-method quil num-qubits addresses num-trials gate-noise measurement-noise)
  (check-type simulation-method simulation-method)
  (check-type quil quil:parsed-program)
  (check-type num-qubits (integer 0))
  (check-type num-trials (integer 0))
  (check-type addresses hash-table)
  (check-type gate-noise (or null alexandria:proper-list))
  (check-type measurement-noise (or null alexandria:proper-list))
  (assert (valid-address-query-p addresses) ()
          "Detected invalid address query in multishot experiment. The ~
           requested addresses should be a JSON object whose keys are ~
           DECLAREd memory names, and whose values are either the true ~
           value to request all memory, or a list of non-negative integer ~
           indexes to request some memory.")
  (assert (and (or (null gate-noise)
                   (= 3 (length gate-noise)))
               (every #'realp gate-noise)))
  (assert (and (or (null measurement-noise)
                   (= 3 (length measurement-noise)))
               (every #'realp measurement-noise)))

  ;; Bail out early if there's no work to actually do.
  (when (or (zerop (hash-table-count addresses))
            (zerop num-trials)
            (loop :for v :being :the :hash-values :of addresses
                  :always (null v)))
    (return-from %perform-multishot (load-time-value (make-hash-table) t)))

  (let ((qvm (make-appropriate-qvm simulation-method quil num-qubits gate-noise measurement-noise))
        (trial-results (make-hash-table :test 'equal
                                        :size (hash-table-count addresses)))
        timing)
    (qvm:load-program qvm quil :supersede-memory-subsystem t)
    (let ((sampling-start (multishot-sampling-start simulation-method qvm gate-noise measurement-noise)))
      (format-log "Running experiment with ~D trial~:P on ~A~:[~; by sampling~]"
                  num-trials
                  (class-name (class-of qvm))
                  sampling-start)
      (with-timing (timing)
        (if sampling-start
            (sample-multishot qvm sampling-start addresses num-trials trial-results)
            (dotimes (trial num-trials)
              (qvm:check-deadline)

              ;; Reset the program counter.
              (setf (qvm::pc qvm) 0)

              ;; Reset the amplitudes, but only if running more than one trial.
              (unless (= 1 num-trials)
                ;; Reset the amplitudes.
                (qvm::reset-quantum-state qvm))

              ;; Every trial starts with fresh classical memory, so that a
              ;; trial can't observe values written by the previous one.
              (qvm::reset-classical-memory qvm)

              ;; Run the program.
              (qvm:run qvm)

              ;; Collect all of the memory that the user requests.
              (collect-result-data qvm addresses trial-results)))))

    (format-log "Finished in ~D ms" timing)
    ;; We collected everything in reverse. So, reverse that.
    (maphash (lambda (k v)
               (setf (gethash k trial-results) (nreverse v)))
             trial-results)
    trial-results))
