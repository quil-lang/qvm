;;;; src/utilities.lisp
;;;;
;;;; Author: Robert Smith

(in-package #:qvm)

;;;; Miscellaneous utilities.

;;; Tuples of Natural Numbers

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +max-nat-tuple-cardinality+ (integer-length most-positive-fixnum)))

(deftype nat-tuple-element ()
  "The set of valid elements in a nat tuple."
  `(integer 0 (#.+max-nat-tuple-cardinality+)))

(deftype nat-tuple-cardinality ()
  "A representation of the set of cardinalities of a nat tuple."
  `(integer 0 #.+max-nat-tuple-cardinality+))

(declaim (inline %make-nat-tuple
                 nat-tuple-cardinality))

(deftype nat-tuple ()
  "The NAT-TUPLE type. A \"nat tuple\" represents an ordered list of non-negative integer indexes.

In the context of the QVM, this represents a particular Hilbert space."
  `(simple-array nat-tuple-element (*)))

(declaim (ftype (function (nat-tuple-cardinality) nat-tuple) %make-nat-tuple))
(defun %make-nat-tuple (n)
  (declare (type nat-tuple-cardinality n))
  (make-array n :element-type 'nat-tuple-element
                :initial-element 0))

(declaim (ftype (function (nat-tuple) nat-tuple-cardinality) nat-tuple-cardinality))
(defun nat-tuple-cardinality (nt)
  "Compute the number of elements in the nat tuple NT."
  (declare (type nat-tuple nt))
  (length nt))

(defun nat-tuple (&rest elements)
  "Create a new nat tuple with the elements ELEMENTS (each of type NAT-TUPLE-ELEMENT)."
  (declare (dynamic-extent elements))
  (let* ((n (length elements))
         (nt (%make-nat-tuple n)))
    (loop :for x :in elements
          :for i :from (1- n) :downto 0
          :do (setf (aref nt i) x))
    nt))

(defmacro do-nat-tuple ((elt nt) &body body)
  "Iterate over the elements of the nat tuple NT in increasing order. The return value is unspecified.

ELT will be bound to the element itself."
  (check-type elt symbol)
  (let ((g-nt (gensym "NT-")))
    `(let ((,g-nt ,nt))
       (declare (type nat-tuple ,g-nt))
       (loop :for ,elt :of-type nat-tuple-element :across ,g-nt
             :do (progn
                   ,@body)))))

(declaim (inline nat-tuple-ref))
(defun nat-tuple-ref (nt i)
  "Extract the Ith element of the nat-tuple NT."
  (declare (type nat-tuple nt)
           (type alexandria:non-negative-fixnum i))
  (aref nt i))

(declaim (inline nat-tuple-position))
(defun nat-tuple-position (nt elt)
  "In what position is ELT in the nat-tuple NT?"
  (declare (type nat-tuple nt)
           (type nat-tuple-element elt))
  (position elt nt))

(defun nat-tuple-complement (n nt)
  "Compute the complement of the nat tuple NT in a universe of (0 1 2 ... N-1)."
  (let* ((nt-len (nat-tuple-cardinality nt))
         (sorted-nt (sort (copy-seq nt) #'<)))
    (assert (< nt-len n))
    (let* ((compl-len (- n nt-len))
           (compl (%make-nat-tuple compl-len))
           (nt-ptr 0)
           (compl-ptr 0))
      (declare (type nat-tuple-element nt-ptr compl-ptr)) ; indexes
      (dotimes (i n compl)
        (declare (type nat-tuple-element i))
        (cond
          ((= compl-ptr compl-len)
           (return-from nat-tuple-complement compl))
          ((and (< nt-ptr nt-len)
                (= i (aref sorted-nt nt-ptr)))
           (incf nt-ptr))
          (t
           (setf (aref compl compl-ptr) i)
           (incf compl-ptr)))))))

(defun copy-hash-table (hash-table)
  "Copy the hash table HASH-TABLE.

NOTE: This will not copy any multiprocessing aspects."
  (check-type hash-table hash-table)
  (let ((ht (make-hash-table
             :test (hash-table-test hash-table)
             :rehash-size (hash-table-rehash-size hash-table)
             :rehash-threshold (hash-table-rehash-threshold hash-table)
             :size (hash-table-size hash-table))))
    (loop :for key :being :each :hash-key :of hash-table
            :using (hash-value value)
          :do (setf (gethash key ht) value)
          :finally (return ht))))

(declaim (inline half))
(defun half (x)
  "Compute the floor of half of the real number X."
  (floor x 2))

(declaim (inline boolean-bit))
(defun boolean-bit (boolean)
  "Convert a generalized boolean BOOLEAN into a good ol' BIT."
  (if boolean 1 0))

(defmacro probabilistically (p &body body)
  "Execute BODY with probability 0 <= P <= 1."
  `(when (< (random 1.0d0) ,p)
     ,@body))

(defmacro multiprobabilistically (&body clauses)
  "Given several `CLAUSES' of the form (PROB &BODY BODY), pick a given clause with probability `PROB', execute its `BODY', and return."
  (let ((amount-names (loop :for clause :in clauses :collect (gensym "AMOUNT")))
        (block-name (gensym))
        (random-name (gensym)))
    `(block ,block-name
       (let* (,@(loop :for amount-name :in amount-names
                      :for (probability . body) :in clauses
                      :collect `(,amount-name ,probability)))
         (assert (<= (+ ,@amount-names) 1d0))
         (let ((,random-name (random 1d0)))
           ,@(loop :for amount-name :in amount-names
                   :for (probability . body) :in clauses
                   :collect `(when (< ,random-name ,amount-name)
                               ,@body
                               (return-from ,block-name))
                   :collect `(decf ,random-name ,amount-name))
           nil)))))

(defmacro defun-inlinable (name lambda-list &body body)
  "Define an INLINE-able function."
  `(progn
     (declaim (inline ,name))
     (defun ,name ,lambda-list ,@body)
     (declaim (notinline ,name))))

(defun map-subdivisions (f total num-ranges)
  "Call the function F on the endpoints of NUM-RANGES half-open (on the right) intervals whose union is [0, TOTAL). The signature of F should be

    START * END -> NIL.
"
  (let ((size (floor total num-ranges)))
    (if (zerop size)
        (funcall f 0 total)
        (loop :for worker :from 1 :to num-ranges
              :for start :from 0 :by size
              :if (= worker num-ranges)
                :do (funcall f start total)
              :else
                :do (funcall f start (+ start size))))))

(declaim (ftype (function (alexandria:non-negative-fixnum alexandria:non-negative-fixnum) list) subdivide))
(defun subdivide (total num-ranges)
  "Subdivide TOTAL (probably representing a vector length) into NUM-RANGES as-equal-as-possible ranges.

The result will be a list of cons cells representing half-open intervals (on the right) whose union is [0, total)."
  (let ((subdivisions nil))
    (map-subdivisions (lambda (start end)
                        (push (cons start end) subdivisions))
                      total
                      num-ranges)
    (nreverse subdivisions)))

(defmacro measuring-gc ((time-var bytes-var) &body body)
  "Execute BODY setting TIME-VAR to the number of milliseconds spent garbage collecting, and BYTES-VAR to roughly the number of bytes allocated."
  #-sbcl
  `(multiple-value-prog1 (progn ,@body)
     (setf ,bytes-var -1)
     (setf ,time-var -1))
  #+sbcl
  (alexandria:with-gensyms (bytes-start)
    `(let ((sb-ext:*gc-run-time* 0)
           (,bytes-start (sb-ext:get-bytes-consed)))
       (multiple-value-prog1 (progn ,@body)
         (setf ,bytes-var (- (sb-ext:get-bytes-consed) ,bytes-start))
         (setf ,time-var (round (* (/ 1000 internal-time-units-per-second)
                                   sb-ext:*gc-run-time*)))))))

;;; Some system-level definitions.

#+unix
(cffi:defcfun (sysconf "sysconf") :long
  (name :int))

#+linux
(cffi:defcfun (%sched-getaffinity "sched_getaffinity") :int
  (pid :int)
  (cpusetsize :unsigned-long)
  (mask :pointer))

(defun affinity-core-count ()
  "The number of logical cores that this process may run on, or NIL if it can't be determined."
  #+linux
  (let ((size 1024))                    ; Room for 8192 cores.
    (cffi:with-foreign-object (mask :uint8 size)
      (and (zerop (%sched-getaffinity 0 size mask))
           (loop :for i :below size
                 :sum (logcount (cffi:mem-aref mask :uint8 i))))))
  #-linux
  nil)

(defun file-integers (path)
  "Parse the first line of the file at PATH as integers separated by spaces, where a word that isn't an integer is parsed as NIL. Return NIL if the file can't be read."
  (let ((line (ignore-errors
               (with-open-file (s path :if-does-not-exist nil)
                 (and s (read-line s nil nil))))))
    (and line
         (loop :with end := 0
               :for start := (position #\Space line :start end :test-not #'char=)
               :while start
               :do (setf end (or (position #\Space line :start start) (length line)))
               :collect (parse-integer line :start start :end end :junk-allowed t)))))

(defun cgroup-core-limit ()
  "The number of logical cores that the cgroup CPU bandwidth limit of this process allows, or NIL if it isn't limited."
  (flet ((limit (quota period)
           (and (integerp quota) (plusp quota)
                (integerp period) (plusp period)
                (max 1 (ceiling quota period)))))
    (or
     ;; cgroup v2: "<quota> <period>", or "max <period>" if unlimited.
     (let ((quota-and-period (file-integers "/sys/fs/cgroup/cpu.max")))
       (limit (first quota-and-period) (second quota-and-period)))
     ;; cgroup v1: The quota is -1 if unlimited.
     (limit (first (file-integers "/sys/fs/cgroup/cpu/cpu.cfs_quota_us"))
            (first (file-integers "/sys/fs/cgroup/cpu/cpu.cfs_period_us"))))))

(defun count-logical-cores ()
  "Compute the number of logical cores available to this process, accounting for its processor affinity and for CPU limits imposed on its container."
  (let ((online (or #+unix (let ((n (ignore-errors (sysconf $sc-nprocessors-onln))))
                             (and (integerp n) (plusp n) n))
                    #+windows (ignore-errors
                               (parse-integer (uiop:getenv "NUMBER_OF_PROCESSORS")))
                    1)))
    (max 1 (min online
                (or (ignore-errors (affinity-core-count)) online)
                (or (ignore-errors (cgroup-core-limit)) online)))))

(defun prepare-for-parallelization (&optional (num-workers (count-logical-cores)))
  "Create a worker pool if none exists or if NUM-WORKERS has changed.

If NUM-WORKERS is not provided, the number of workers will be set to the number of logical cores of your machine.
This function does nothing if NUM-WORKERS workers have already been created.
If NUM-WORKERS is provided it should be less than or equal to the number of logical cores of your machine.

NOTE: This must be called before computations can be done.
"
  (check-type num-workers (integer 1))
  (when (> num-workers (count-logical-cores))
    (warn
     "The number of workers for parallelization exceeds the ~
       number of cores. This could be because ~
       #'QVM:PREPARE-FOR-PARALLELIZATION was called too early. ~
       The number of workers is ~D and the number of logical ~
       cores is ~D."
     num-workers
     (count-logical-cores)))
  (unless (or (null lparallel:*kernel*)
              (= (lparallel:kernel-worker-count) num-workers)) ; force creating a new kernel
    (lparallel:end-kernel :wait t)) ; Sets lparallel:*kernel* to nil as a side effect
  (when (null lparallel:*kernel*)
    (setf lparallel:*kernel*
          (lparallel:make-kernel num-workers :name "QVM Worker")))

  (values))

;;; Bit Injection/Ejection

(declaim (inline inject-bit))
(defun inject-bit (x n)
  "Inject a 0 at the nth position. Example:

    (INJECT-BIT #b1111 1) => #b11101
"
  (declare #.*optimize-dangerously-fast*
           (type alexandria:non-negative-fixnum x)
           (type nat-tuple-element n))
  (let ((left (ash (dpb 0 (byte n 0) x) 1))
        (right (ldb (byte n 0) x)))
    (declare (type alexandria:non-negative-fixnum left right))
    (the alexandria:non-negative-fixnum (logior left right))))

(defun inject-bit-code (n)
  (check-type n nat-tuple-element)
  `(lambda (x)
     (declare #.*optimize-dangerously-fast*
              (type alexandria:non-negative-fixnum x))
     (let ((left (ash (dpb 0 (byte ,n 0) x) 1))
           (right (ldb (byte ,n 0) x)))
       (declare (type alexandria:non-negative-fixnum left right))
       (the alexandria:non-negative-fixnum (logior left right)))))

(declaim (inline eject-bit))
(defun eject-bit (x n)
  "Remove the nth bit. Example:

    (EJECT-BIT #b1101 1) => #b111
"
  (declare #.*optimize-dangerously-fast*
           (type alexandria:non-negative-fixnum x)
           (type nat-tuple-element n))
  (let ((left (dpb 0 (byte n 0) (ash x -1)))
        (right (ldb (byte n 0) x)))
    (declare (type alexandria:non-negative-fixnum left right))
    (the alexandria:non-negative-fixnum (logior left right))))

(defun eject-bit-code (n)
  (check-type n nat-tuple-element)
  `(lambda (x)
     (declare #.*optimize-dangerously-fast*
              (type alexandria:non-negative-fixnum x))
     (let ((left (dpb 0 (byte ,n 0) (ash x -1)))
           (right (ldb (byte ,n 0) x)))
       (declare (type alexandria:non-negative-fixnum left right))
       (the alexandria:non-negative-fixnum (logior left right)))))

(defun gray-encode (n)
  "Compute the Nth Gray code."
  (check-type n (integer 0))
  (logxor n (ash n -1)))

(defun gray-bit (n)
  "Let G(n) be the Nth number in Gray code order with G(0) = 0, i.e., GRAY-ENCODE. Then
    (G (1+ n)) == (LOGXOR (G n) (ASH 1 (GRAY-BIT n)))."
  (check-type n (integer 0))
  (labels ((%gray-bit (n)
             (if (oddp n)
                 1
                 (1+ (%gray-bit (floor n 2))))))
    (1- (%gray-bit (1+ n)))))

(global-vars:define-global-var **random-state-lock** (bt:make-lock "QVM random state lock")
  "A lock that serializes the derivation of new random states from MT19937:*RANDOM-STATE*.")

(defun random-key (length)
  "Return a vector of LENGTH random (UNSIGNED-BYTE 32)s drawn from MT19937:*RANDOM-STATE*."
  (let ((key (make-array length :element-type '(unsigned-byte 32))))
    (dotimes (i length key)
      (setf (aref key i) (random #x100000000)))))

(defun integer-key (n)
  "Return the (UNSIGNED-BYTE 32) digits of the non-negative integer N, least significant first, as a vector of length at least one."
  (let ((key (make-array (max 1 (ceiling (integer-length n) 32))
                         :element-type '(unsigned-byte 32))))
    (dotimes (i (length key) key)
      (setf (aref key i) (ldb (byte 32 (* 32 i)) n)))))

(defun seeded-random-state (seed)
  "Return a new MT19937 random state that has been initialized from SEED, which should be either NIL, a non-negative integer, or a specialized vector of (UNSIGNED-BYTE 32).

An integer or vector seed results in a reproducible random state, and distinct integers result in distinct random states. NIL results in a random state seeded from the current value of MT19937:*RANDOM-STATE*, which may be done safely from several threads at once."
  (check-type seed
              (or null
                  (integer 0)
                  (array (unsigned-byte 32) (*))))
  ;; MAKE-RANDOM-OBJECT is not exported, but it the recommended
  ;; function to use for seeding in the MT19937 sources.
  (mt19937::make-random-object
   :state (mt19937:init-random-state
           (etypecase seed
             (null
              (bt:with-lock-held (**random-state-lock**)
                (random-key 8)))
             (array
              seed)
             ;; MT19937 can be seeded directly with a non-zero 32-bit
             ;; integer; other integers are seeded with their digits.
             ((integer 1 #xFFFFFFFF)
              seed)
             (integer
              (integer-key seed))))))

(defun initialize-random-state ()
  "Initialize the active MT19937 random state using the current time."
  (setf mt19937:*random-state* (mt19937:make-random-state t)))

(defun cl-random-state ()
  "Return a new CL:RANDOM-STATE seeded from MT19937:*RANDOM-STATE*."
  #+sbcl
  (sb-ext:seed-random-state (random-key 8))
  #-sbcl
  (make-random-state t))

(defmacro with-random-state ((state) &body body)
  "Execute BODY with the MT19937 random state STATE as the source of randomness. CL:*RANDOM-STATE* is also bound to a state seeded from STATE, so that randomness from CL:RANDOM (as used by the stabilizer QVM) is reproducible too."
  `(let* ((mt19937:*random-state* ,state)
          (*random-state* (cl-random-state)))
     ,@body))

(defun round-up-to-next-multiple (x multiple)
  "Round X up to the next multiple of MULTIPLE."
  (check-type x (integer 0))
  (check-type multiple (integer 1))
  (* multiple (ceiling x multiple)))


;;; Macros for parallel processing

(defun call-on-ranges-in-parallel (function ranges)
  "Call the function FUNCTION on the START and END of each cons (START . END) in the list RANGES: on the first one in the calling thread, and on the others using the workers of LPARALLEL:*KERNEL*. Return a vector of the results, in the order of RANGES. If a call signals an error, signal it in the calling thread.

Every call has finished when this function returns, even by a nonlocal exit, because the calls may use data that the caller is about to abandon."
  (let* ((channel (lparallel:make-channel))
         (results (make-array (length ranges)))
         (workers-calls (max 0 (1- (length ranges))))
         ;; The number of calls by workers that haven't finished, plus
         ;; one until the caller is done. Whoever brings it to zero
         ;; wakes the caller, if necessary. Waking the caller once,
         ;; rather than for each call, makes this much faster.
         (pending (list (1+ workers-calls)))
         #-sbcl
         (lock (bt:make-lock "QVM parallel calls"))
         (finished (bt:make-semaphore))
         (failure nil)
         (submitted 0))
    (declare (type alexandria:non-negative-fixnum workers-calls submitted))
    (flet ((finish (n)
             ;; Mark N of the pending calls as finished, and return
             ;; true if they were the last ones.
             (= n #+sbcl (sb-ext:atomic-decf (car pending) n)
                  #-sbcl (bt:with-lock-held (lock)
                           (prog1 (car pending) (decf (car pending) n))))))
      (flet ((call (k start end)
               (unwind-protect
                    (handler-case (setf (svref results k) (funcall function start end))
                      (error (condition)
                        (setf failure condition)))
                 (when (finish 1)
                   (bt:signal-semaphore finished)))
               nil))
        (unwind-protect
             (progn
               (loop :for (start . end) :in (rest ranges)
                     :for k :from 1
                     :do (lparallel:submit-task channel #'call k start end)
                         (incf submitted))
               (unless (endp ranges)
                 (destructuring-bind (start . end) (first ranges)
                   (setf (svref results 0) (funcall function start end)))))
          ;; Also account for the calls that couldn't be submitted.
          (unless (finish (1+ (- workers-calls submitted)))
            (bt:wait-on-semaphore finished)))))
    (when failure
      (error failure))
    results))

(defmacro with-parallel-subdivisions ((start end count &key num-divisions force-parallel) &body body)
  (alexandria:with-gensyms (compute-part)
    (alexandria:once-only (count num-divisions)
      `(when (plusp ,count)
         (flet ((,compute-part (,start ,end)
                  (declare (type fixnum ,start ,end))
                  ,@body))
           (cond
             ;; Do we want to parallelize? Maybe not...
             ((and (not ,force-parallel) (< ,count (expt 2 *qubits-required-for-parallelization*)))
              (,compute-part 0 ,count))
             ;; Fire on all cylinders.
             (t
              (call-on-ranges-in-parallel
               #',compute-part
               (subdivide ,count (or ,num-divisions (lparallel:kernel-worker-count)))))))
         nil))))


(defmacro pdotimes ((i n &optional ret) &body body)
  "Selectively perform DOTIMES or LPARALLEL:DOTIMES, depending on
whether the number of iterations N exceeds the threshold set by
*QUBITS-REQUIRED-FOR-PARALLELIZATION*."
  (alexandria:once-only (n)      
    `(if (> ,n (expt 2  *qubits-required-for-parallelization*))
         (lparallel:pdotimes (,i ,n ,ret)
           ,@body)
         (dotimes (,i ,n ,ret)
           ,@body))))

(defmacro sum-dotimes ((i range) &body body)
  "Compute the sum of BODY for I in ranging over 0 <= I < RANGE. RANGE must be a non-negative fixnum."
  (multiple-value-bind (body decls) (alexandria:parse-body body :documentation nil :whole nil)
    (alexandria:with-gensyms (sum)
      `(let ((,sum (flonum 0)))
         (declare (type flonum ,sum))
         (dotimes (,i ,range ,sum)
           ,@decls
           (incf ,sum (progn ,@body)))))))

(defmacro psum-dotimes ((i range) &body body)
  "Compute the sum of BODY for I in ranging over 0 <= I < RANGE. RANGE must be a non-negative fixnum."
  (alexandria:with-gensyms (sum partial-sum start end worker-function range-once)
    `(let ((,range-once ,range))
       (declare (type alexandria:non-negative-fixnum ,range-once))
       (if (< ,range-once (expt 2 *qubits-required-for-parallelization*))
           (locally (declare #.*optimize-dangerously-fast*)
             (loop :with ,sum :of-type flonum := (flonum 0)
                   :for ,i :of-type alexandria:non-negative-fixnum :below ,range-once
                   :do (incf ,sum (the flonum (progn ,@body)))
                   :finally (return ,sum)))
           (flet ((,worker-function (,start ,end)
                    (declare (type alexandria:non-negative-fixnum ,start)
                             (type alexandria:non-negative-fixnum ,end))
                    (locally (declare #.*optimize-dangerously-fast*)
                      (loop :with ,partial-sum :of-type flonum := (flonum 0)
                            :for ,i :of-type alexandria:non-negative-fixnum :from ,start :below ,end
                            :do (incf ,partial-sum (the flonum (progn ,@body)))
                            :finally (return ,partial-sum)))))
             (declare (ftype (function (alexandria:non-negative-fixnum alexandria:non-negative-fixnum) flonum) ,worker-function))
             ;; Add the partial sums in a fixed order, so that the
             ;; result doesn't depend on which worker finishes first.
             (loop :for ,partial-sum :across (call-on-ranges-in-parallel
                                              #',worker-function
                                              (subdivide ,range-once (lparallel:kernel-worker-count)))
                   :sum (the flonum ,partial-sum) :of-type flonum))))))

(defun power-of-two-p (n)
  "Is N equal to some non-negative integer power of two?"
  (check-type n unsigned-byte)
  (and (plusp n) (zerop (logand n (1- n)))))
