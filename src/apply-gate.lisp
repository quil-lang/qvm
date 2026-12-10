;;;; src/apply-gate.lisp
;;;;
;;;; Author: Robert Smith

(in-package #:qvm)

;;; This file implements the functionality for applying operators to
;;; different quantum STATEs using the protocol defined by
;;; APPLY-GATE-TO-STATE.  If a new quantum STATE is defined, define new
;;; protocol methods for that STATE type.

;;; Warm the cache when compiling, so that loading the QVM doesn't run
;;; the compiler.
(precompile-apply-matrix-operator-functions)

(defun reduced-density-matrix (psi qubits d)
  "Trace out the complement of the validated tuple QUBITS in PSI."
  (declare (type quantum-state psi) (type nat-tuple qubits)
           (type alexandria:positive-fixnum d) #.*optimize-dangerously-fast*)
  (let* ((blocks (floor (length psi) d))
         (offsets (make-array d :element-type 'amplitude-address))
         (ordered (sort (copy-seq qubits) #'<))
         (mask (set-qubit-components-of-amplitude-address 0 (1- d) qubits)))
    (dotimes (j d)
      (setf (aref offsets j) (set-qubit-components-of-amplitude-address 0 j qubits)))
    (labels ((partial (start end)
               (declare (type alexandria:non-negative-fixnum start end))
               (let ((rho (make-matrix d))
                     (column (make-lisp-cflonum-vector d))
                     (base start))
                 (declare (type amplitude-address base))
                 (do-nat-tuple (q ordered) (setf base (inject-bit base q)))
                 (loop :repeat (- end start)
                       :do (dotimes (j d)
                             (setf (aref column j) (aref psi (logior base (aref offsets j)))))
                           (dotimes (i d)
                             (let ((a (aref column i)))
                               (dotimes (j (1+ i))
                                 (incf (aref rho i j) (* a (conjugate (aref column j)))))))
                           ;; Increment the spectator bits, skipping QUBITS.
                           (setf base (logandc2 (1+ (logior base mask)) mask)))
                 rho))
             (add-into (a b)
               (declare (type quantum-operator a b))
               (dotimes (i (array-total-size a) a)
                 (incf (row-major-aref a i) (row-major-aref b i)))))
      (let ((rho (cond
                   ((< (length psi) (ash 1 *qubits-required-for-parallelization*))
                    (partial 0 blocks))
                   (t
                    (reduce #'add-into (call-on-ranges-in-parallel
                                        #'partial (subdivide blocks (lparallel:kernel-worker-count))))))))
        (declare (type quantum-operator rho))
        (dotimes (i d rho)
          (dotimes (j i) (setf (aref rho j i) (conjugate (aref rho i j)))))))))

(defun reduced-kraus-weight (effect rho state-size)
  "Compute Tr(EFFECT RHO). A false second value means roundoff can dominate the result."
  (declare (type quantum-operator effect rho) (type alexandria:positive-fixnum state-size)
           #.*optimize-dangerously-fast*)
  (let ((weight 0d0)
        (bound 0d0)
        (d (array-dimension rho 0)))
    (dotimes (i d)
      (dotimes (j d)
        (let* ((e (aref effect j i))
               (r (aref rho i j))
               (re (* (realpart e) (realpart r)))
               (im (* (imagpart e) (imagpart r))))
          (incf weight (- re im))
          (incf bound (+ (abs re) (abs im))))))
    ;; RHO itself accumulated STATE-SIZE/D outer products, so allow for
    ;; cancellation there as well as in this final trace.
    (values weight (or (zerop bound)
                       (> weight (* 8 double-float-epsilon (+ (* d d) (floor state-size d)) bound))))))

(defun direct-kraus-weight (op state qubits)
  "Measure the squared norm of OP applied to a scratch copy of STATE on QUBITS. Use this for very wide channels and when cancellation makes the reduced-state probability unreliable."
  (let* ((psi (state-elements state))
         (trial (if (= (length psi) (length (%trial-amplitudes state)))
                    (%trial-amplitudes state)
                    (setf (%trial-amplitudes state) (make-lisp-cflonum-vector (length psi))))))
    (copy-wavefunction psi trial)
    (apply-matrix-operator op trial qubits)
    (psum #'probability trial)))

(defun apply-trajectory-action (action state qubits &optional single)
  "Sample and apply one branch of ACTION to STATE on QUBITS. SINGLE denotes a bare Kraus operator, which consumes no random draw."
  (let* ((psi (state-elements state))
         (qs (apply #'nat-tuple qubits))
         (ops (trajectory-action-operators action))
         (fixed (trajectory-action-cdf action)))
    (declare (type simple-vector ops) (type quantum-state psi))
    (cond
      (fixed
       (apply-matrix-operator (svref (trajectory-action-unitaries action)
                                     (if single 0 (sample-cumulative-distribution fixed)))
                              psi qs))
      (single
       ;; Conditional evolution under a single nonunitary operator.
       (prog1 (apply-matrix-operator (svref ops 0) psi qs)
         (normalize-wavefunction psi)))
      (t
       (loop :for op :across ops :do (check-matrix-operator-arguments op psi qs))
       (let* ((d (array-dimension (svref ops 0) 0))
              (rho (and (<= d 64) (reduced-density-matrix psi qs d)))
              (weights (make-array (length ops) :element-type 'flonum))
              (cdf (make-array (length ops) :element-type 'flonum))
              (sum 0d0))
         (loop :for op :across ops :for effect :across (trajectory-action-effects action)
               :for i :from 0
               :do (multiple-value-bind (p reliable)
                       (when rho (reduced-kraus-weight effect rho (length psi)))
                     (let ((weight (if reliable p (direct-kraus-weight op state qs))))
                       (setf (aref weights i) weight
                             (aref cdf i) (incf sum weight)))))
         (unless (plusp sum) (error "No Kraus branch has nonzero probability."))
         (let* ((j (sample-cumulative-distribution cdf))
                (op (svref ops j))
                (p (aref weights j)))
           (cond
             ;; For a wide gate the operator can dwarf the state. Apply the
             ;; cached matrix and rescale the smaller vector by its known norm.
             ((and (null rho) (> (array-total-size op) (length psi)))
              (apply-matrix-operator op psi qs)
              (normalize-wavefunction psi :length (sqrt p)))
             (t (apply-matrix-operator (normalized-kraus-operator op p) psi qs)))))))))

(defun %evolve-pure-state-stochastically (kraus-map state qubits)
  "Prepare KRAUS-MAP for trajectory sampling and apply its selected branch to STATE."
  (let* ((single (typep kraus-map 'quil:gate))
         (matrices (cond
                     (single (list (quil:gate-matrix kraus-map)))
                     (t (loop :for k :in kraus-map
                              :collect (adt:match superoperator k
                                         ((single-kraus u) (quil:gate-matrix u))
                                         (_ (error "The elements of KRAUS-MAP must be SINGLE-KRAUS."))))))))
    (apply-trajectory-action
     (cached-kraus-data (state-kraus-cache state) kraus-map matrices #'prepare-trajectory-action)
     state qubits single)))

(defun apply-factored-density-action (factors state qubits ghost-qubits)
  "Apply each Kraus pair in FACTORS to the columns and rows of STATE and sum the results. A single pair acts in place without workspace."
  (let ((rho (state-elements state))
        (columns (apply #'nat-tuple qubits))
        (rows (apply #'nat-tuple ghost-qubits)))
    (declare (type quantum-state rho))
    (flet ((apply-factor (pair vec)
             (apply-matrix-operator (cdr pair) vec columns)
             (apply-matrix-operator (car pair) vec rows))
           (add-into (dst src)
             (declare (type quantum-state dst src) #.*optimize-dangerously-fast*)
             (pdotimes (i (length dst)) (incf (aref dst i) (aref src i)))))
      (cond
        ((endp (rest factors)) (apply-factor (first factors) rho))
        (t
         (let ((sum (density-workspace state 'temporary-state)))
           (copy-wavefunction rho sum)
           (apply-factor (first factors) sum)
           (loop :for (factor . more) :on (rest factors)
                 :do (cond
                       (more
                        (let ((work (density-workspace state 'kraus-work)))
                          (copy-wavefunction rho work)
                          (apply-factor factor work)
                          (add-into sum work)))
                       (t ; The last term can overwrite the input.
                        (apply-factor factor rho)
                        (add-into rho sum))))))))))

(defun apply-density-action (action state qubits)
  "Apply a prepared supermatrix or list of Kraus pairs to STATE on QUBITS in Quil argument order."
  (let ((rows (mapcar (alexandria:curry #'+ (num-qubits state)) qubits)))
    (etypecase action
      (quantum-operator
       (apply-matrix-operator action (state-elements state)
                              (apply #'nat-tuple (append rows qubits))))
      (list (apply-factored-density-action action state qubits rows))))
  state)

(defun %evolve-density-matrix-with-superoperator (gate state qubits &rest parameters)
  "Apply GATE, a Quil gate or superoperator, to the row-major density matrix in STATE on QUBITS."
  (let ((matrices (density-kraus-matrices gate parameters (ash 1 (length qubits)))))
    (apply-density-action (cached-kraus-data (state-kraus-cache state) gate matrices #'make-density-action)
                          state qubits)))

(global-vars:define-global-var **validation-cache-directory**
    (tg:make-weak-hash-table :test 'eq :weakness ':key))
(global-vars:define-global-var **validation-cache-directory-lock**
    (bt:make-lock "Kraus cache registration"))

(defun thread-validation-cache ()
  "Return this thread's cache for definitions made before there is a QVM state.
State-owned cache hits do not consult this directory. Its keys, and the keys
of each thread's cache, are weak."
  (let ((thread (bt:current-thread)))
    #+sb-thread
    (let ((directory **validation-cache-directory**))
      (sb-thread:barrier (:read))
      (alexandria:when-let ((cache (gethash thread directory)))
        (return-from thread-validation-cache cache)))
    (bt:with-lock-held (**validation-cache-directory-lock**)
      (or (gethash thread **validation-cache-directory**)
          (let ((directory (tg:make-weak-hash-table :test 'eq :weakness ':key))
                (cache (tg:make-weak-hash-table :test 'eq :weakness ':key)))
            ;; Published directories are immutable. Registration copies only
            ;; the directory of live threads, not their channel entries.
            (maphash (lambda (k v) (setf (gethash k directory) v)) **validation-cache-directory**)
            (setf (gethash thread directory) cache)
            #+sb-thread (sb-thread:barrier (:write))
            (setf **validation-cache-directory** directory)
            cache)))))

(defun validated-kraus-entry (matrices &optional state)
  "Validate MATRICES without constructing Quil gates. Return a cache entry whose CAR is an immutable snapshot. The CDR is filled only when a caller needs the gate."
  (let* ((cache (if state (state-validation-cache state) (thread-validation-cache)))
         (entry (gethash matrices cache))
         (snapshot (car entry)))
    (cond
      ((and snapshot (every #'eq matrices (kraus-snapshot-sources snapshot))
            (same-kraus-matrices-p matrices (kraus-snapshot-operators snapshot)))
       entry)
      (t
       (setf (gethash matrices cache)
             (cons (cond
                     ;; A rule or an initarg may already have been validated
                     ;; before STATE existed. Share only its immutable snapshot.
                     (state (car (validated-kraus-entry matrices)))
                     (t (check-kraus-ops matrices)
                        (make-kraus-snapshot (copy-list matrices)
                                             (mapcar #'magicl-matrix-to-quantum-operator matrices))))
                   nil))))))

(defun convert-to-kraus-list (matrices &optional state)
  "Return the superoperator for MATRICES, preparing its action for STATE if supplied. Wrapping the matrices as Quil gates checks their dimensions at conversion time, not when installing a noise rule."
  (let ((entry (validated-kraus-entry matrices state)))
    (or (cdr entry)
        (let* ((snapshot (car entry))
               (operators (kraus-snapshot-operators snapshot))
               (components (mapcar #'ensure-superoperator (kraus-snapshot-sources snapshot)))
               ;; For an unscoped, wide channel wait until application to
               ;; prepare the action: the caller may need only one kind.
               (both (and (null state) (<= (array-dimension (first operators) 0) 8))))
          (setf (cdr entry)
                (prepared-kraus-list
                 (make-prepared-channel
                  snapshot components
                  (when (or both (typep state 'density-matrix-state)) (make-density-action operators))
                  (when (or both (typep state 'pure-state)) (prepare-trajectory-action operators)))))))))

(defun current-channel-action (plan state action build)
  "Use the prepared ACTION while PLAN's source matrices are unchanged. If a retained channel was edited, or prepared for a different state type, build the needed action in STATE's private cache."
  (let* ((snapshot (prepared-channel-snapshot plan))
         (matrices (kraus-snapshot-sources snapshot)))
    (if (and action (same-kraus-matrices-p matrices (kraus-snapshot-operators snapshot)))
        action
        (cached-kraus-data (state-kraus-cache state) plan matrices build))))

(defgeneric apply-gate-to-state (gate state qubits &rest parameters)
  (:documentation "Apply a gate GATE to the state STATE on the sub-Hilbert space defined by the NAT-TUPLE of qubit indexes QUBITS. PARAMETERS is a list of numeric parameters passed to a dynamic gate.")
  
  ;; Gates of all kinds, including those with modifiers, are applied
  ;; to pure states according to the plans of their matrices.
  ;;
  ;; TODO: A SEQUENCE-GATE could also be applied one gate of its
  ;; sequence at a time. A relatively complex sequence gate may have a
  ;; matrix that is far too large to handle.
  (:method ((gate quil:gate) (state pure-state) qubits &rest parameters)
    (apply-operator-plan (gate-operator-plan gate parameters)
                         (state-elements state)
                         (apply #'nat-tuple qubits)))
  
  (:method ((gate compiled-matrix-gate-application) 
            (state pure-state) qubits &rest parameters)
    (declare (ignore qubits))
    (assert (null parameters) (parameters) "Parameters don't make sense for a COMPILED-MATRIX-GATE-APPLICATIONs.")
    (funcall (compiled-gate-apply-operator gate)
             (compiled-matrix gate)
             (state-elements state)))
  
  (:method ((gate compiled-inlined-matrix-gate-application) 
            (state pure-state) qubits &rest parameters)
    (declare (ignore qubits))
    (assert (null parameters) (parameters) "Parameters don't make sense for a COMPILED-INLINED-MATRIX-GATE-APPLICATIONs.")
    (funcall (compiled-gate-apply-operator gate)
             (state-elements state)))
  
  (:method ((gate compiled-permutation-gate-application) 
            (state pure-state) qubits &rest parameters)
    (declare (ignore qubits))
    (assert (null parameters) (parameters) "Parameters don't make sense for a COMPILED-PERMUTATION-GATE-APPLICATIONs.")
    (funcall (compiled-gate-apply-operator gate) (state-elements state)))
  
  (:method ((gate superoperator) (state pure-state) qubits &rest parameters)
    ;; Apply a superoperator GATE to a PURE-STATE STATE using
    ;; stochastic pure state evolution.
    (declare (ignore parameters))
    (adt:match superoperator gate
               ((kraus-list kraus-map)
                (%evolve-pure-state-stochastically kraus-map 
                                                   state
                                                   qubits))
               ((prepared-kraus-list plan)
                (apply-trajectory-action (current-channel-action plan state (prepared-channel-trajectory plan)
                                                                 #'prepare-trajectory-action)
                                         state qubits))
               ((single-kraus kraus-operator)
                (%evolve-pure-state-stochastically kraus-operator state qubits))))
  
  (:method ((gate superoperator) (state density-matrix-state) qubits &rest parameters)
    (adt:match superoperator gate
      ((prepared-kraus-list plan)
       (assert (null parameters) (parameters) "Parameters don't make sense for simple gates.")
       (apply-density-action (current-channel-action plan state (prepared-channel-density plan)
                                                     #'make-density-action)
                             state qubits))
      ((kraus-list ks)
       (if (endp ks) state
           (apply #'%evolve-density-matrix-with-superoperator gate state qubits parameters)))
      ((single-kraus u)
       (apply #'%evolve-density-matrix-with-superoperator u state qubits parameters))))
  
  (:method ((gate quil:gate) (state density-matrix-state) qubits &rest parameters)
    (apply #'%evolve-density-matrix-with-superoperator gate state qubits parameters)))
