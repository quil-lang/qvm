;;;; handle-request.lisp
;;;;
;;;; Author: Robert Smith

(in-package #:qvm-app)

(defun process-quil (quil)
  "Prepare the PARSED-PROGRAM QUIL for more efficient execution. Currently this only includes remapping the qubits to a minimal sequential set from 0 to (num-qubits-used - 1). Return two values: the processed Quil code and the mapping vector.

The mapping vector V specifies that the qubit as specified in the program V[i] has been mapped to qubit i.

The qubits of a persistent wavefunction are physical, and programs act on them across requests, so they are not remapped. In that case, the mapping vector is NIL."
  (when **persistent-wavefunction**
    (return-from process-quil (values quil nil)))
  (let* ((mapping (cl-quil.frontend:compute-qubit-mapping quil))
         (trivial-mapping-p
           (loop :for x :across mapping
                 :for i :from 0
                 :always (= x i))))
    ;; Wavefunctions and probabilities are reported in terms of the
    ;; renumbered qubits, so their order must be preserved, as
    ;; documented in qvm(1).
    (assert (loop :for i :from 1 :below (length mapping)
                  :always (< (aref mapping (1- i)) (aref mapping i)))
            ()
            "The qubit mapping ~A doesn't preserve the order of the qubits."
            mapping)
    (unless trivial-mapping-p
      (format-log "Mapping qubits: ~{~A~^, ~}"
                  (loop :for x :across mapping
                        :for i :from 0
                        :when (/= i x)
                          :collect (format nil "~D -> ~D" x i)))
      (quil:transform 'quil:compress-qubits quil))
    (values quil mapping)))

;;; Errors

(define-condition insufficient-memory (error)
  ((needed :initarg :needed
           :reader insufficient-memory-needed)
   (available :initarg :available
              :reader insufficient-memory-available))
  (:report (lambda (condition stream)
             (format stream "The request needs ~D MiB of memory, but only ~D MiB is available ~
                             while the server handles other requests. Try again later."
                     (ceiling (insufficient-memory-needed condition) (expt 1024 2))
                     (floor (insufficient-memory-available condition) (expt 1024 2)))))
  (:documentation "An error signaled when a request needs more memory than is available at the moment."))

(defun error-response (status-code condition)
  "Respond to the current request with the HTTP status STATUS-CODE, reporting CONDITION."
  (setf (tbnl:return-code*) status-code
        (tbnl:content-type*) "application/json; charset=utf-8")
  (error-json (princ-to-string condition)))

;;; Memory
;;;
;;; Requests share a budget of the Lisp heap, so that they can't
;;; exhaust it. Requests reserve what they put on the heap: states
;;; allocated there, copies of states and scratch space, which are
;;; always there, and the memory needed to parse the request and to
;;; return its results.

(defun state-octets (num-qubits)
  "The number of octets of a state of NUM-QUBITS qubits with the current simulation method."
  (* qvm::+octets-per-cflonum+
     (ecase *simulation-method*
       (pure-state (expt 2 num-qubits))
       (full-density-matrix (expt 4 num-qubits)))))

(defun kraus-noise-p (quil)
  "Does the program QUIL define noisy gates with Kraus operators?"
  (some (lambda (isn) (typep isn 'cl-quil.frontend:pragma-add-kraus))
        (quil:parsed-program-executable-code quil)))

(defun request-octets (quil num-qubits &key (copies 0) (values 0))
  "An estimate of the number of octets of the Lisp heap needed to simulate the program QUIL on NUM-QUBITS qubits with the current simulation method, making COPIES copies of the state, and returning VALUES values."
  (+ (ceiling
      (* (state-octets num-qubits)
         (+ copies
            ;; The state, unless it's allocated elsewhere.
            (if (and (null **persistent-wavefunction**)
                     (subtypep *allocation-description* 'qvm:lisp-allocation))
                1
                0)
            (ecase *simulation-method*
              ;; The trial amplitudes of a simulation with Kraus
              ;; operators.
              (pure-state (if (kraus-noise-p quil) 1 0))
              ;; A temporary state, and the copy made to apply a
              ;; channel.
              (full-density-matrix 2)))))
     (* *octets-per-result* values)))

(defun free-heap-octets ()
  "The number of octets of the Lisp heap that aren't in use, including those used by garbage."
  #+sbcl
  (- (sb-ext:dynamic-space-size) (sb-kernel:dynamic-usage))
  #-sbcl
  nil)

(defun reserve-memory (octets)
  "Reserve OCTETS of the server's memory budget for a request, signaling an error if they aren't available."
  (when *memory-budget*
    (when (> octets *memory-budget*)
      (user-input-error "The request needs ~D MiB of memory, but the server can't provide more than ~D MiB."
                        (ceiling octets (expt 1024 2))
                        (floor *memory-budget* (expt 1024 2))))
    (bt:with-lock-held (**memory-lock**)
      (let ((available (- *memory-budget* **memory-reserved**)))
        (when (> octets available)
          (error 'insufficient-memory :needed octets :available available)))
      (incf **memory-reserved** octets))
    ;; The garbage of earlier requests is collected when the collector
    ;; next runs, which may be too late for this request.
    #+sbcl
    (when (> octets (free-heap-octets))
      (sb-ext:gc :full t)))
  nil)

(defun release-memory (octets)
  "Release OCTETS of the server's memory budget reserved by RESERVE-MEMORY."
  (when *memory-budget*
    (bt:with-lock-held (**memory-lock**)
      (decf **memory-reserved** octets)))
  nil)

(defmacro with-memory-reservation ((octets) &body body)
  "Execute BODY with OCTETS of the server's memory budget reserved for it."
  (alexandria:once-only (octets)
    `(progn
       (reserve-memory ,octets)
       (unwind-protect (progn ,@body)
         (release-memory ,octets)))))

(defun initialize-memory-budget ()
  "Set *MEMORY-BUDGET* from the part of the Lisp heap that remains for requests."
  #+sbcl
  (progn
    (sb-ext:gc :full t)
    (setf *memory-budget* (floor (* 8/10 (free-heap-octets))))))

(defvar *request-finalizers*)
(setf (documentation '*request-finalizers* 'variable)
      "A list of finalizers that free the foreign memory allocated for the request being handled.")

(defclass request-c-allocation (qvm:c-allocation)
  ()
  (:documentation "An allocation in foreign memory which, if made while handling a request, is freed when the request has been handled."))

(defmethod qvm:allocate-vector :around ((description request-c-allocation))
  (multiple-value-bind (vector finalizer) (call-next-method)
    (when (boundp '*request-finalizers*)
      (push finalizer *request-finalizers*))
    (values vector finalizer)))

;;; Request fields

(defun get-random-state (seed)
  "Return a new random state for a request. If the request provides SEED, which must be a non-negative integer, the random state is reproducible."
  (unless (or (null seed) (typep seed '(integer 0)))
    (user-input-error "The rng-seed must be a non-negative integer, not ~S." seed))
  (qvm:seeded-random-state seed))

(defun required-field (js field)
  "The value of the field named FIELD of the request JS, which must exist."
  (multiple-value-bind (value present?) (gethash field js)
    (unless present?
      (user-input-error "Expected the field ~A to exist." field))
    value))

(defun trials-field (js)
  "The number of trials requested by the request JS."
  (let ((trials (required-field js "trials")))
    (unless (typep trials '(integer 0))
      (user-input-error "The trials must be a non-negative integer, not ~S." trials))
    trials))

(defun pauli-noise-field (js field)
  "The Pauli noise probabilities given by the field named FIELD of the request JS, if any."
  (let ((noise (gethash field js)))
    (unless (or (null noise)
                (and (alexandria:proper-list-p noise)
                     (= 3 (length noise))
                     (every (lambda (p) (and (realp p) (<= 0 p 1))) noise)
                     (<= (reduce #'+ noise) 1)))
      (user-input-error "The ~A must be a list of three probabilities that sum to at most one." field))
    noise))

(defun parse-quil-string (string)
  "Parse STRING, from a request, as a Quil program."
  (unless (stringp string)
    (user-input-error "Expected a Quil program as a string."))
  (handler-case
      (let ((quil:*allow-unresolved-applications* t))
        (quil:safely-parse-quil string))
    (error (c)
      (user-input-error "Couldn't parse the Quil program: ~A" c))))

(defun get-quil-instrs-field (hash-table)
  (or (gethash "quil-instructions" hash-table)
      (gethash "compiled-quil" hash-table)
      (gethash "uncompiled-quil" hash-table)))

(defun parse-quil-field (js)
  "Parse the Quil program of the request JS."
  (let ((string (get-quil-instrs-field js)))
    (unless string
      (user-input-error "Expected a QUIL-INSTRUCTIONS type field to exist."))
    (parse-quil-string string)))

(defun check-results-count (trials values-per-trial)
  "Signal an error if TRIALS trials, of VALUES-PER-TRIAL values each, are too many."
  (when (> trials *max-results*)
    (user-input-error "The request asks for ~D trials, but at most ~D can be run."
                      trials *max-results*))
  (when (> (* trials values-per-trial) *max-results*)
    (user-input-error "The request asks for ~D values, but at most ~D can be returned."
                      (* trials values-per-trial) *max-results*)))

(defun multishot-values-per-trial (quil addresses)
  "The number of values per trial of a multishot request for the ADDRESSES of the program QUIL."
  (loop :for name :being :the :hash-keys :of addresses
          :using (hash-value indexes)
        :sum (if (eq indexes t)
                 (let ((descriptor (find name (quil:parsed-program-memory-definitions quil)
                                         :key #'quil:memory-descriptor-name
                                         :test #'string=)))
                   (if descriptor (quil:memory-descriptor-length descriptor) 0))
                 (length indexes))))

(defparameter *max-json-depth* 32
  "The deepest nesting of arrays and objects that a request may have.")

(defun check-json-depth (string)
  "Signal an error if the JSON text STRING nests arrays and objects more than *MAX-JSON-DEPTH* deep, which would exhaust the stack of the JSON parser."
  (let ((depth 0)
        (in-string nil)
        (escaped nil))
    (loop :for c :across string
          :do (cond
                (escaped
                 (setf escaped nil))
                (in-string
                 (case c
                   ((#\\) (setf escaped t))
                   ((#\") (setf in-string nil))))
                (t
                 (case c
                   ((#\") (setf in-string t))
                   ((#\[ #\{)
                    (when (< *max-json-depth* (incf depth))
                      (user-input-error "A request may not nest arrays and objects more than ~D deep."
                                        *max-json-depth*)))
                   ((#\] #\}) (decf depth))))))))

(defun request-body-length (request)
  "The length of the body of the HTTP request REQUEST, in octets."
  (or (ignore-errors (parse-integer (tbnl:header-in ':content-length request)))
      0))

(defun read-request-body (request)
  "Read the body of the HTTP request REQUEST as a JSON object."
  (let* ((text (ignore-errors (tbnl:raw-post-data :request request :force-text t)))
         (js (and (stringp text)
                  (progn
                    (check-json-depth text)
                    (ignore-errors (yason:parse text))))))
    (unless (hash-table-p js)
      (user-input-error "A request must be a JSON object, encoded in UTF-8."))
    js))

(defun send-json (writer)
  "Respond to the current request with the JSON that the function WRITER writes to the character stream that it's called with. Large responses aren't collected into a string first."
  (setf (tbnl:content-type*) "application/json; charset=utf-8")
  (let ((stream (flexi-streams:make-flexi-stream (tbnl:send-headers) :external-format ':utf-8)))
    (funcall writer stream)
    (finish-output stream))
  nil)

(defparameter *request-types*
  '(("ping" . :ping)
    ("version" . :version)
    ("info" . :info)
    ("multishot" . :multishot)
    ("multishot-measure" . :multishot-measure)
    ("expectation" . :expectation)
    ("wavefunction" . :wavefunction)
    ("probabilities" . :probabilities)
    ("run-for-effect" . :run-for-effect))
  "The types of requests, and the keywords that name them.")

(defun request-type (js)
  "The keyword naming the type of the request JS."
  (let ((type (required-field js "type")))
    (or (and (stringp type)
             (cdr (assoc type *request-types* :test #'string-equal)))
        (user-input-error "Unknown request type ~S." type))))

;;; Requests

(defun handle-post-request (request)
  ;; The request is parsed, and its program stays parsed, while it's
  ;; handled.
  (with-memory-reservation ((* *octets-per-request-octet* (request-body-length request)))
    (let* ((js (read-request-body request))
           (type (request-type js))
           (user-id (tbnl:header-in* ':X-USER-ID request)))
      ;; Basic logging. Don't log credentials like the X-API-KEY.
      (format-log "Got ~(~A~) request~@[ from user ID ~S~]" type user-id)
      (qvm:with-random-state ((get-random-state (gethash "rng-seed" js)))
        (case type
          ;; For simple tests.
          ((:ping)
           (handle-ping))

          ;; Get the version of everything.
          ((:version)
           (handle-version))

          ;; Get misc info about the simulation mode, shared memory, etc.
          ((:info)
           (handle-info))

          (otherwise
           (let ((qvm:*deadline* (request-deadline)))
             ;; Requests use the persistent wavefunction one at a time.
             (if **persistent-wavefunction**
                 (bt:with-lock-held (**persistent-wavefunction-lock**)
                   (handle-simulation-request type js))
                 (handle-simulation-request type js)))))))))

(defun handle-simulation-request (type js)
  (let ((gate-noise (pauli-noise-field js "gate-noise"))
        (measurement-noise (pauli-noise-field js "measurement-noise")))
    (ecase type
      ;; Multishot experiments.
      ((:multishot)
       (let* ((addresses (required-field js "addresses"))
              (num-trials (trials-field js))
              (quil (process-quil (parse-quil-field js)))
              (num-qubits (cl-quil:qubits-needed quil)))
         (unless (valid-address-query-p addresses)
           (user-input-error "The addresses must be a JSON object whose keys are DECLAREd memory ~
                              names, and whose values are either true, to request all of the ~
                              memory, or a list of non-negative integer indexes."))
         (let ((values (multishot-values-per-trial quil addresses)))
           (check-results-count num-trials values)
           (with-memory-reservation ((request-octets quil num-qubits :values (* num-trials values)))
             (let ((results (perform-multishot *simulation-method* quil num-qubits addresses num-trials
                                               :gate-noise gate-noise
                                               :measurement-noise measurement-noise)))
               (check-type results hash-table)
               (send-json (lambda (s) (yason:encode results s))))))))

      ;; Multishot with final measure.
      ((:multishot-measure)
       (let ((qubits (required-field js "qubits"))
             (num-trials (trials-field js)))
         (unless (and (alexandria:proper-list-p qubits)
                      (every (lambda (q) (typep q '(integer 0))) qubits))
           (user-input-error "The qubits must be a list of non-negative integers."))
         (check-results-count num-trials (length qubits))
         (multiple-value-bind (quil relabeling)
             (process-quil (parse-quil-field js))
           ;; Qubits that the program doesn't use don't need to be
           ;; simulated, since they're measured as 0.
           (let ((num-qubits (cl-quil:qubits-needed quil)))
             ;; The prepared state is copied.
             (with-memory-reservation ((request-octets quil num-qubits
                                                       :copies 1
                                                       :values (* num-trials (length qubits))))
               (let ((results (perform-multishot-measure
                               *simulation-method*
                               quil
                               num-qubits
                               qubits
                               num-trials
                               relabeling)))
                 (send-json (lambda (s) (encode-list-as-json-list results s)))))))))

      ;; Expectation value computation.
      ((:expectation)
       (let* ((state-prep (parse-quil-string (required-field js "state-preparation")))
              (operators (let ((operators (required-field js "operators")))
                           (unless (alexandria:proper-list-p operators)
                             (user-input-error "The operators must be a list of Quil programs."))
                           (mapcar #'parse-quil-string operators)))
              (num-qubits (loop :for p :in (cons state-prep operators)
                                :maximize (cl-quil:qubits-needed p))))
         ;; A pure state is copied to apply the operators. For a density
         ;; matrix, an operator is made into a matrix, which is
         ;; multiplied by the density matrix, and these matrices are the
         ;; size of the state.
         (with-memory-reservation ((request-octets state-prep num-qubits
                                                   :copies (ecase *simulation-method*
                                                             (pure-state 1)
                                                             (full-density-matrix 5))
                                                   :values (length operators)))
           (let ((results (perform-expectation *simulation-method* state-prep operators num-qubits
                                               :gate-noise gate-noise
                                               :measurement-noise measurement-noise)))
             (with-output-to-string (s)
               (encode-list-as-json-list results s))))))

      ;; Wavefunction computation.
      ((:wavefunction)
       (let* ((quil (process-quil (parse-quil-field js)))
              (num-qubits (cl-quil:qubits-needed quil)))
         (with-memory-reservation ((request-octets quil num-qubits))
           (let ((qvm (perform-wavefunction *simulation-method* quil num-qubits
                                            :gate-noise gate-noise
                                            :measurement-noise measurement-noise))
                 send-response-time)
             (with-timing (send-response-time)
               (setf (tbnl:content-type*) "application/octet-stream")
               (setf (tbnl:header-out ':ACCEPT) "application/octet-stream")
               (setf (tbnl:content-length*)
                     (qvm:octets-required-for-quantum-state (qvm::amplitudes qvm)))
               (let ((reply-stream (tbnl:send-headers)))
                 ;; Write out the wavefunction.
                 (qvm:map-amplitudes
                  qvm
                  (lambda (z) (write-complex-double-float-as-binary z reply-stream)))))
             (format-log "Response sent in ~D ms." send-response-time)))))

      ((:probabilities)
       (let* ((quil (process-quil (parse-quil-field js)))
              (num-qubits (cl-quil:qubits-needed quil)))
         ;; The probabilities of a pure state take half as much memory
         ;; as the state.
         (with-memory-reservation ((request-octets quil num-qubits
                                                   :copies (ecase *simulation-method*
                                                             (pure-state 1/2)
                                                             (full-density-matrix 0))))
           (let (send-response-time)
             (multiple-value-bind (qvm probabilities)
                 (perform-probabilities *simulation-method* quil num-qubits
                                        :gate-noise gate-noise
                                        :measurement-noise measurement-noise)
               (declare (ignore qvm))
               (with-timing (send-response-time)
                 (setf (tbnl:content-type*) "application/octet-stream")
                 (setf (tbnl:header-out ':ACCEPT) "application/octet-stream")
                 (setf (tbnl:content-length*)
                       (* qvm::+octets-per-flonum+ (length probabilities)))
                 (let ((reply-stream (tbnl:send-headers)))
                   (map nil
                        (lambda (x) (write-double-float-as-binary x reply-stream))
                        probabilities))))
             (format-log "Response sent in ~D ms." send-response-time)))))

      ((:run-for-effect)
       (let* ((quil (process-quil (parse-quil-field js)))
              (num-qubits (cl-quil:qubits-needed quil)))
         (with-memory-reservation ((request-octets quil num-qubits))
           (perform-run-for-effect *simulation-method* quil num-qubits
                                   :gate-noise gate-noise
                                   :measurement-noise measurement-noise))
         (load-time-value
          (with-output-to-string (s)
            (yason:encode t s))))))))

(defun handle-post-request-and-cleanup (request)
  "Call HANDLE-POST-REQUEST, responding to errors, and free the foreign memory allocated for the request."
  (let ((*request-finalizers* '()))
    (unwind-protect
         (handler-case (handle-post-request request)
           ((or user-input-error api-method-not-implemented) (c)
             (error-response tbnl:+http-bad-request+ c))
           ((or insufficient-memory qvm:deadline-exceeded) (c)
             (error-response tbnl:+http-service-unavailable+ c))
           ;; Running out of memory or stack isn't an ERROR. Unwinding
           ;; recovers from it, and the client may try again later.
           (storage-condition (c)
             (format-log :err "Ran out of resources handling the request: ~A" c)
             (setf (tbnl:return-code*) tbnl:+http-service-unavailable+
                   (tbnl:content-type*) "application/json; charset=utf-8")
             (error-json "The server ran out of memory while handling the request."))
           ;; Errors due to the program, whose descriptions are useful
           ;; to the client. Other errors are internal, and are
           ;; reported generically (see ACCEPTOR-STATUS-MESSAGE).
           ((or simple-error
                arithmetic-error
                qvm:invalid-instruction-encountered
                qvm::memory-index-out-of-bounds)
               (c)
             (format-log :err "Error handling the request: ~A" c)
             (error-response tbnl:+http-internal-server-error+ c)))
      ;; The response has been sent, so the memory isn't needed. This
      ;; frees it without waiting for the garbage collector.
      (mapc #'funcall *request-finalizers*))))
