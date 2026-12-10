;;;; src/wavefunction.lisp
;;;;
;;;; Author: Robert Smith

(in-package #:qvm)

;;;; This file mostly deals with the manipulation of a
;;;; wavefunction. This is a relatively barebones interface; the
;;;; intention is that one uses QVM-like objects to do calculations.

;;; This is very dangerous, unfortunately. With safety > 0, we slow
;;; down 33%. With none of the optimizations in this file, we slow
;;; down >100%. It might be worth doing a finer-grained study of the
;;; functions to optimize.
(declaim #.*optimize-dangerously-fast*)

;;;; Wavefunction manipulation

(deftype amplitude-address ()
  "An address into an array of amplitudes."
  `(integer 0 (,(expt 2 +max-nat-tuple-cardinality+))))

(declaim (inline index-to-address))
(defun index-to-address (index qubit state)
  "Given an amplitude index INDEX, find the amplitude address for the INDEX'th basis state with QUBIT in the STATE state.

Specifically, given an integer whose bit string is

    INDEX = LLLLRRRR,

compute the address

    Result = LLLL{0,1}RRRR

which is the index with a {1, 0} injected at the QUBIT'th position."
  (declare (type nat-tuple-element qubit)
           (type amplitude-address index)
           (type bit state)
           #.*optimize-dangerously-fast*)
  (dpb state (byte 1 qubit) (inject-bit index qubit)))

(declaim (ftype (function (cflonum) flonum) probability)
         (inline probability))
(defun probability (amplitude)
  "Convert an amplitude into a probability."
  (declare (type cflonum amplitude))
  (let ((re (realpart amplitude))
        (im (imagpart amplitude)))
    (declare (type flonum re im))
    (+ (* re re) (* im im))))

(declaim (ftype (function (quantum-state nat-tuple-element) flonum)
                wavefunction-ground-state-probability))
(defun-inlinable wavefunction-ground-state-probability (wavefunction qubit)
  "Compute the probability that qubit QUBIT is in the ground state."
  (declare #.*optimize-dangerously-fast*)
  (psum-dotimes (i (half (length wavefunction)))
    (let ((address (inject-bit i qubit)))
      (declare (type amplitude-address address))
      (probability (aref wavefunction address)))))

(declaim (ftype (function (quantum-state nat-tuple-element) flonum)
                wavefunction-excited-state-probability))
(defun-inlinable wavefunction-excited-state-probability (wavefunction qubit)
  "Compute the probability that qubit QUBIT is in the excited state."
  (declare #.*optimize-dangerously-fast*)
  (psum-dotimes (i (half (length wavefunction)))
    (let ((address (index-to-address i qubit 1)))
      (declare (type amplitude-address address))
      (probability (aref wavefunction address)))))

(declaim (ftype (function (quantum-state) nat-tuple-cardinality) wavefunction-qubits)
         (inline wavefunction-qubits))
(defun wavefunction-qubits (wavefunction)
  "The number of qubits represented by the wavefunction WAVEFUNCTION."
  (declare (type quantum-state wavefunction))
  (max 1 (1- (integer-length (length wavefunction)))))

(declaim (ftype (function (quantum-state) quantum-state) bring-to-zero-state))
(defun-inlinable bring-to-zero-state (v)
  "Modify the quantum state V to be |...000>."
  (declare (type quantum-state v)
           #.*optimize-dangerously-fast*)
  (if (< (wavefunction-qubits v) *qubits-required-for-parallelization*)
      (dotimes (i (length v))
        (setf (aref v i) (cflonum 0)))
      (lparallel:pdotimes (i (length v))
        (setf (aref v i) (cflonum 0))))

  (setf (aref v 0) (cflonum 1))
  v)

(defun copy-wavefunction (wf &optional destination)
  "Create a copy of the wavefunction WF. If DESTINATION is NIL, allocate a new vector on the Lisp heap. If DESTINATION is provided, copy the wavefunction WF into the DESTINATION vector. Only copy as many elements as can be copied, namely min(|wf|, |destination|)."
  (declare (type quantum-state wf)
           (type (or null quantum-state) destination))
  (let ((length (if (null destination)
                    (length wf)
                    (min (length wf) (length destination)))))
    (if (<= *qubits-required-for-parallelization* (1- (integer-length length)))
        (let ((copy (if (null destination)
                        (make-lisp-cflonum-vector length) ; Allocate fresh vector.
                        destination)))
          (declare (type quantum-state copy))
          (lparallel:pdotimes (i length copy)
            (setf (aref copy i) (aref wf i))))
        (if (null destination)
            (copy-seq wf)
            (replace destination wf)))))


(defun-inlinable set-qubit-components-of-amplitude-address (address flags qubits)
  "Set the amplitude address to the bits within the non-negative integer FLAGS for the corresponding tuple of qubit indices QUBITS. (Ordered LSB to MSB.)"
  (declare (type nat-tuple qubits)
           (type alexandria:non-negative-fixnum flags)
           (type amplitude-address address))
  (do-nat-tuple (qubit qubits)
    (if (logbitp 0 flags)
        (setf address (dpb 1 (byte 1 qubit) address))
        (setf address (dpb 0 (byte 1 qubit) address)))
    (setf flags (ash flags -1)))
  address)


(defun-inlinable map-reordered-amplitudes (starting-address function qubits)
  "Iterate through all variations of the amplitude address STARTING-ADDRESS, varying the qubits specified by the tuple QUBITS. For each newly loaded address, call the function FUNCTION.

FUNCTION should be a binary function, and will receive (1) an index running from 0 below 2^|qubits|, and (2) the varied amplitude address."
  (declare (type nat-tuple qubits)
           (type (function (alexandria:non-negative-fixnum alexandria:non-negative-fixnum) *) function)
           (inline set-qubit-components-of-amplitude-address))
  (let ((number-of-iterations (expt 2 (nat-tuple-cardinality qubits))))
    (dotimes (combo number-of-iterations)
      (let ((address (set-qubit-components-of-amplitude-address starting-address combo qubits)))
        (funcall function combo address)))))


(defun-inlinable map-reordered-amplitudes-in-parallel-truly (starting-address function qubits)
  "Parallel version of #'MAP-REORDERED-AMPLITUDES."
  (declare (type nat-tuple qubits)
           (type (function (alexandria:non-negative-fixnum alexandria:non-negative-fixnum) *) function)
           (inline set-qubit-components-of-amplitude-address))
  (let ((number-of-iterations (expt 2 (nat-tuple-cardinality qubits))))
    (lparallel:pdotimes (combo number-of-iterations)
      (let ((address (set-qubit-components-of-amplitude-address starting-address combo qubits)))
        (funcall function combo address)))))

(defun-inlinable map-reordered-amplitudes-in-parallel (starting-address function qubits)
  "Parallel version of #'MAP-REORDERED-AMPLITUDES, when the number of qubits is large enough."
  (if (<= *qubits-required-for-parallelization* (nat-tuple-cardinality qubits))
      (map-reordered-amplitudes-in-parallel-truly starting-address function qubits)
      (map-reordered-amplitudes starting-address function qubits)))


(defun-inlinable map-complement (function n qubits)
  "An optimized call to

    (MAP-REORDERED-AMPLITUDES 0 FUNCTION (NAT-TUPLE-COMPLEMENT N QUBITS))

up to amplitude ordering."
  (declare (type nat-tuple qubits)
           (type (function (alexandria:non-negative-fixnum amplitude-address) *) function)
           (type (and (integer 1) nat-tuple-cardinality) n))
  (let ((complement-size (- n (nat-tuple-cardinality qubits))))
    (declare (type nat-tuple-cardinality complement-size))
    (let ((qubits-list (sort (copy-seq qubits) #'<)))
      (declare (type nat-tuple qubits-list))
      (dotimes (i (expt 2 complement-size))
        (declare (type alexandria:non-negative-fixnum i))
        (let ((j i))
          (declare (type alexandria:non-negative-fixnum j))
          (do-nat-tuple (q qubits-list)
            ;; (declare (type nat-tuple-element q))
            (setf j (inject-bit j q)))
          (funcall function i j))))))

(defun-inlinable map-complement-in-parallel-truly (function n qubits)
  "A parallel version of #'MAP-COMPLEMENT."
  (declare (type nat-tuple qubits)
           (type (function (alexandria:non-negative-fixnum amplitude-address) *) function)
           (type (and (integer 1) nat-tuple-cardinality) n))
  (let ((complement-size (- n (nat-tuple-cardinality qubits))))
    (declare (type nat-tuple-cardinality complement-size))
    (let ((qubits-list (sort (copy-seq qubits) #'<)))
      (declare (type nat-tuple qubits-list))
      (lparallel:pdotimes (i (expt 2 complement-size))
        (declare (type alexandria:non-negative-fixnum i))
        (let ((j i))
          (declare (type alexandria:non-negative-fixnum j))
          (do-nat-tuple (q qubits-list)
            ;; (declare (type nat-tuple-element q))
            (setf j (inject-bit j q)))
          (funcall function i j))))))

(defun-inlinable map-complement-in-parallel (function n qubits)
  "A parallel version of #'MAP-COMPLEMENT, when the number of qubits is large enough."
  (declare (type nat-tuple qubits)
           (type (function (alexandria:non-negative-fixnum amplitude-address) *) function)
           (type (and (integer 1) nat-tuple-cardinality) n))
  (if (<= *qubits-required-for-parallelization* n)
      (map-complement-in-parallel-truly function n qubits)
      (map-complement function n qubits)))

(defun extract-amplitudes (wavefunction qubits starting-address)
  "Returns a column vector of amplitudes represented by the tuple of qubits QUBITS."
  (declare (type nat-tuple qubits)
           (type quantum-state wavefunction)
           (inline map-reordered-amplitudes))
  (let ((col (make-lisp-cflonum-vector (expt 2 (nat-tuple-cardinality qubits)))))
    (flet ((extract (combo address)
             (setf (aref col combo) (aref wavefunction address))
             nil))
      (declare (dynamic-extent #'extract))
      (map-reordered-amplitudes
       starting-address
       #'extract
       qubits))
    col))

(defun insert-amplitudes (wavefunction column qubits starting-address)
  "Given a column vector of amplitudes COLUMN representing the qubits QUBITS, insert this state back into WAVEFUNCTION."
  (declare (type nat-tuple qubits)
           (type quantum-state wavefunction column)
           (inline map-reordered-amplitudes))
  (flet ((insert (combo address)
           (setf (aref wavefunction address) (aref column combo))
           nil))
    (declare (dynamic-extent #'insert))
    (map-reordered-amplitudes
     starting-address
     #'insert
     qubits)))

(defmacro with-modified-amplitudes ((col wavefunction qubits starting-address) &body body)
  "Given a quantum state WAVEFUNCTION, a NAT-TUPLE of qubits QUBITS, and a starting address STARTING-ADDRESS, bind dynamically to the symbol COL the list of amplitudes that correspond to the qubits provided."
  (check-type col symbol)
  (alexandria:with-gensyms (combo address insert extract)
    (alexandria:once-only (wavefunction qubits starting-address)
      `(locally (declare (type nat-tuple ,qubits)
                         (type quantum-state ,wavefunction)
                         (inline map-reordered-amplitudes))
         (let ((,col (make-lisp-cflonum-vector (expt 2 (nat-tuple-cardinality ,qubits)))))
           (declare (type quantum-state ,col)
                    (dynamic-extent ,col))
           (flet ((,extract (,combo ,address)
                    (setf (aref ,col ,combo) (aref ,wavefunction ,address))
                    nil)
                  (,insert (,combo ,address)
                    (setf (aref ,wavefunction ,address) (aref ,col ,combo))
                    nil))
             (declare (dynamic-extent #',extract #',insert)
                      (inline ,extract ,insert))
             ;; Extract
             (map-reordered-amplitudes
              ,starting-address
              #',extract
              ,qubits)

             ;; Execute BODY
             (progn
               ,@body)

             ;; Insert
             (map-reordered-amplitudes
              ,starting-address
              #',insert
              ,qubits)

             nil))))))

(defun-inlinable apply-operator (operator wavefunction qubits)
  "Apply an operator OPERATOR to the amplitudes of WAVEFUNCTION specified by the qubits QUBITS. OPERATOR shall be a unary function taking a QUANTUM-STATE as an argument and modifying it."
  (declare (type quantum-state wavefunction)
           (type (function (quantum-state) *) operator)
           (inline map-reordered-amplitudes-in-parallel map-complement-in-parallel))
  (flet ((fast-multiply-in (combo address)
           (declare (ignore combo))
           (with-modified-amplitudes (col wavefunction qubits address)
             (funcall operator col)))

         ;; This is the old way of doing it. It is kept for posterity
         ;; and pedagogy.
         #+#:unused
         (multiply-in (combo address)
           (declare (ignore combo))
           (let* ((x (extract-amplitudes wavefunction qubits address))
                  (Ux (matrix-multiply operator x)))
             (insert-amplitudes wavefunction Ux qubits address))
           nil))
    ;; FAST-MULTIPLY-IN may be called by worker threads, so it isn't
    ;; stack allocated.
    (declare (inline fast-multiply-in))

    (map-complement-in-parallel
     #'fast-multiply-in
     (wavefunction-qubits wavefunction)
     qubits)

    ;; Again, we show this variation for pedagogical reasons.
    #+unused
    (map-reordered-amplitudes-in-parallel
     0
     #'fast-multiply-in
     (nat-tuple-complement (wavefunction-qubits wavefunction) qubits)))

  ;; Return the wavefunction.
  wavefunction)

(defun check-matrix-operator-arguments (matrix wavefunction qubits)
  "Signal an error unless the operator MATRIX acts on exactly as many qubits as there are in the nat tuple QUBITS, and QUBITS are distinct qubits of WAVEFUNCTION."
  (declare (type quantum-operator matrix)
           (type quantum-state wavefunction)
           (type nat-tuple qubits))
  (let ((k (nat-tuple-cardinality qubits))
        ;; Unlike WAVEFUNCTION-QUBITS, this is zero for a single
        ;; amplitude.
        (num-qubits (1- (integer-length (length wavefunction)))))
    (unless (= (expt 2 k) (array-dimension matrix 0) (array-dimension matrix 1))
      (error "Can't apply a ~Dx~D operator to the ~D qubit~:P ~A."
             (array-dimension matrix 0) (array-dimension matrix 1) k (reverse (coerce qubits 'list))))
    (dotimes (i k)
      (let ((q (aref qubits i)))
        (unless (< q num-qubits)
          (error "Can't apply an operator to qubit ~D of a ~D-qubit wavefunction." q num-qubits))
        (loop :for j :from (1+ i) :below k
              :when (= q (aref qubits j))
                :do (error "Can't apply an operator to qubit ~D more than once." q))))))

(defun %apply-matrix-operator (matrix wavefunction qubits)
  "Apply the matrix operator MATRIX to the amplitudes of WAVEFUNCTION specified by the qubits QUBITS, without checking the arguments, using the kernel for dense operators on as many qubits if there is one."
  (declare (type quantum-state wavefunction)
           (type quantum-operator matrix)
           (type nat-tuple qubits)
           (inline apply-operator))
  (let* ((k (nat-tuple-cardinality qubits))
         (kernel (find-matrix-kernel k)))
    (cond
      ((null kernel)
       (flet ((multiply-by-operator (column)
                (matrix-multiply matrix column)))
         ;; MULTIPLY-BY-OPERATOR may be called by worker threads, so
         ;; it isn't stack allocated.
         (declare (inline multiply-by-operator))
         (apply-operator #'multiply-by-operator wavefunction qubits)))
      ((= k 1)
       (funcall kernel matrix wavefunction (nat-tuple-ref qubits 0)))
      ((= k 2)
       (funcall kernel matrix wavefunction (nat-tuple-ref qubits 0) (nat-tuple-ref qubits 1)))
      ((= k 3)
       (funcall kernel matrix wavefunction
                (nat-tuple-ref qubits 0) (nat-tuple-ref qubits 1) (nat-tuple-ref qubits 2)))
      (t
       (apply kernel matrix wavefunction (coerce qubits 'list)))))
  wavefunction)

(defun-inlinable apply-matrix-operator (matrix wavefunction qubits)
  "Apply the matrix operator MATRIX to the amplitudes of WAVEFUNCTION specified by the qubits QUBITS (a NAT-TUPLE)."
  (declare (type quantum-state wavefunction)
           (type quantum-operator matrix))
  (check-matrix-operator-arguments matrix wavefunction qubits)
  (%apply-matrix-operator matrix wavefunction qubits))


;;;; Operator plans

;;; Most gates have sparse matrices. Their structure lets them be
;;; applied with much less work than a dense matrix multiplication,
;;; which is especially important for gates on more than one qubit.
;;; Since the structure doesn't depend on the qubits a gate is applied
;;; to, it's determined once per gate, and recorded in a plan.

(defstruct (operator-plan (:constructor %make-operator-plan)
                          (:copier nil)
                          (:predicate nil))
  "A plan for applying the quantum operator MATRIX, depending on its KIND:

    :IDENTITY    MATRIX is the identity, so nothing needs to be done.

    :MONOMIAL    MATRIX has one nonzero entry in each row and column. It is represented by the CYCLE-LENGTHS, CYCLE-ELEMENTS, CYCLE-FACTORS and UNIT-FACTORS-P arguments of APPLY-MONOMIAL-OPERATOR.

    :CONTROLLED  MATRIX is the identity on the basis states in which one of the bits CONTROL-BITS of its indexes is zero, and TARGET-MATRIX on the others. Bit J of the indexes of TARGET-MATRIX is bit (NAT-TUPLE-REF TARGET-BITS J) of those of MATRIX.

    :DENSE       MATRIX is applied as it is.

A plan is never modified, so it may be shared by several threads."
  (matrix nil :type quantum-operator :read-only t)
  (kind ':dense :type (member :identity :monomial :controlled :dense) :read-only t)
  (cycle-lengths nil :type (or null (simple-array alexandria:array-index (*))) :read-only t)
  (cycle-elements nil :type (or null (simple-array alexandria:array-index (*))) :read-only t)
  (cycle-factors nil :type (or null quantum-state) :read-only t)
  (unit-factors-p nil :type boolean :read-only t)
  (control-bits 0 :type alexandria:non-negative-fixnum :read-only t)
  (target-bits nil :type (or null nat-tuple) :read-only t)
  (target-matrix nil :type (or null quantum-operator) :read-only t))

(defun monomial-operator-plan (matrix)
  "Return a plan of kind :MONOMIAL or :IDENTITY for the quantum operator MATRIX if it has exactly one nonzero entry in each row and column, and NIL otherwise."
  (declare (type quantum-operator matrix)
           (optimize (safety 1)))
  (let* ((size (array-dimension matrix 0))
         ;; The row of the nonzero entry of each column, or -1.
         (image (make-array size :element-type 'fixnum :initial-element -1))
         (row-used (make-array size :element-type 'bit :initial-element 0)))
    (declare (type alexandria:array-length size)
             (dynamic-extent image row-used))
    (dotimes (col size)
      (dotimes (row size)
        (unless (zerop (aref matrix row col))
          (when (or (/= -1 (aref image col))
                    (= 1 (sbit row-used row)))
            (return-from monomial-operator-plan nil))
          (setf (aref image col) row
                (sbit row-used row) 1)))
      (when (= -1 (aref image col))
        (return-from monomial-operator-plan nil)))
    ;; IMAGE is a permutation. Collect its cycles, leaving out the
    ;; basis states that MATRIX doesn't change.
    (let ((visited (make-array size :element-type 'bit :initial-element 0))
          (lengths (make-array size :element-type 'alexandria:array-index :initial-element 0))
          (elements (make-array size :element-type 'alexandria:array-index :initial-element 0))
          (factors (make-array size :element-type 'cflonum :initial-element (cflonum 0)))
          (num-cycles 0)
          (num-elements 0))
      (declare (dynamic-extent visited lengths elements factors)
               (type alexandria:array-index num-cycles num-elements))
      (dotimes (start size)
        (cond
          ((= 1 (sbit visited start)))
          ((and (= start (aref image start))
                (= (cflonum 1) (aref matrix start start)))
           (setf (sbit visited start) 1))
          (t
           (loop :for i :of-type alexandria:array-index := start :then (aref image i)
                 :do (setf (sbit visited i) 1
                           (aref elements num-elements) i
                           (aref factors num-elements) (aref matrix (aref image i) i))
                     (incf num-elements)
                     (incf (aref lengths num-cycles))
                 :until (= start (aref image i)))
           (incf num-cycles))))
      (if (zerop num-cycles)
          (%make-operator-plan :matrix matrix :kind ':identity)
          (%make-operator-plan
           :matrix matrix
           :kind ':monomial
           :cycle-lengths (subseq lengths 0 num-cycles)
           :cycle-elements (subseq elements 0 num-elements)
           :cycle-factors (subseq factors 0 num-elements)
           :unit-factors-p (loop :for i :below num-elements
                                 :always (= (cflonum 1) (aref factors i))))))))

(defun controlled-operator-plan (matrix)
  "Return a plan of kind :CONTROLLED for the quantum operator MATRIX if it is the identity on the basis states in which some of the bits of its indexes are zero, and the other bits are at most three, and NIL otherwise."
  (declare (type quantum-operator matrix)
           (optimize (safety 1)))
  (let* ((size (array-dimension matrix 0))
         (num-bits (1- (integer-length size)))
         (control-bits 0))
    (declare (type alexandria:array-length size)
             (type nat-tuple-cardinality num-bits)
             (type alexandria:non-negative-fixnum control-bits))
    (flet ((identity-where-zero-p (bit)
             ;; Are the rows and columns of the indexes whose bit BIT
             ;; is zero those of the identity?
             (dotimes (i size t)
               (unless (logbitp bit i)
                 (dotimes (j size)
                   (let ((delta (if (= i j) (cflonum 1) (cflonum 0))))
                     (unless (and (= delta (aref matrix i j))
                                  (= delta (aref matrix j i)))
                       (return-from identity-where-zero-p nil))))))))
      (dotimes (bit num-bits)
        (when (identity-where-zero-p bit)
          (setf control-bits (logior control-bits (ash 1 bit))))))
    (let ((target-bits (loop :for bit :below num-bits
                             :unless (logbitp bit control-bits)
                               :collect bit)))
      (when (and (plusp control-bits)
                 (<= 1 (length target-bits) 3))
        (flet ((index (target-index)
                 ;; The index of MATRIX whose control bits are one,
                 ;; and whose target bits are those of TARGET-INDEX.
                 (loop :with index := control-bits
                       :for bit :in target-bits
                       :for j :from 0
                       :when (logbitp j target-index)
                         :do (setf index (logior index (ash 1 bit)))
                       :finally (return index))))
          (let* ((target-size (expt 2 (length target-bits)))
                 (target-matrix (make-matrix target-size)))
            (dotimes (row target-size)
              (dotimes (col target-size)
                (setf (aref target-matrix row col)
                      (aref matrix (index row) (index col)))))
            (%make-operator-plan :matrix matrix
                                 :kind ':controlled
                                 :control-bits control-bits
                                 :target-bits (coerce target-bits 'nat-tuple)
                                 :target-matrix target-matrix)))))))

(defun plan-operator (matrix)
  "Make an OPERATOR-PLAN for the quantum operator MATRIX, which must not be modified afterwards."
  (declare (optimize (safety 1)))
  (check-type matrix quantum-operator)
  (let ((size (array-dimension matrix 0)))
    (assert (and (= size (array-dimension matrix 1))
                 (power-of-two-p size))
            (matrix)
            "The operator isn't a square matrix whose size is a power of two."))
  (or (monomial-operator-plan matrix)
      (controlled-operator-plan matrix)
      (%make-operator-plan :matrix matrix :kind ':dense)))

(defun apply-operator-plan (plan wavefunction qubits)
  "Apply the operator planned by the OPERATOR-PLAN PLAN to the amplitudes of WAVEFUNCTION specified by the qubits QUBITS (a NAT-TUPLE), as APPLY-MATRIX-OPERATOR would apply the plan's matrix."
  (declare (type operator-plan plan)
           (type quantum-state wavefunction)
           (type nat-tuple qubits))
  (let ((matrix (operator-plan-matrix plan)))
    (check-matrix-operator-arguments matrix wavefunction qubits)
    (if (null *available-kernels*)
        (%apply-matrix-operator matrix wavefunction qubits)
        (ecase (operator-plan-kind plan)
          ((:identity)
           nil)
          ((:monomial)
           (apply-monomial-operator wavefunction
                                    qubits
                                    (operator-plan-cycle-lengths plan)
                                    (operator-plan-cycle-elements plan)
                                    (operator-plan-cycle-factors plan)
                                    (operator-plan-unit-factors-p plan)))
          ((:controlled)
           (let* ((targets (operator-plan-target-bits plan))
                  (target-matrix (operator-plan-target-matrix plan))
                  (mask (index-address-offset (1- (expt 2 (nat-tuple-cardinality qubits))) qubits))
                  (fixed (index-address-offset (operator-plan-control-bits plan) qubits)))
             (flet ((target (j)
                      (nat-tuple-ref qubits (nat-tuple-ref targets j))))
               (ecase (nat-tuple-cardinality targets)
                 ((1) (apply-1q-operator target-matrix wavefunction
                                         (target 0)
                                         mask fixed))
                 ((2) (apply-2q-operator target-matrix wavefunction
                                         (target 0) (target 1)
                                         mask fixed))
                 ((3) (apply-3q-operator target-matrix wavefunction
                                         (target 0) (target 1) (target 2)
                                         mask fixed))))))
          ((:dense)
           (%apply-matrix-operator matrix wavefunction qubits)))))
  wavefunction)

(declaim (ftype (function ((function (cflonum) flonum) quantum-state) flonum) psum))
(defun-inlinable psum (f state)
  "Sum F over STATE, in parallel above the parallelization threshold."
  (declare (type (function (cflonum) flonum) f)
           (type quantum-state state))
  ;; Calling the generic F boxes the complex argument and the real result.
  (if (eq f #'probability)
      (psum-dotimes (i (length state)) (probability (aref state i)))
      (psum-dotimes (i (length state)) (funcall f (aref state i)))))

(declaim (ftype (function (quantum-state) (flonum 0)) %serial-norm))
(defun-inlinable %serial-norm (wavefunction)
  (loop :with s :of-type flonum := (flonum 0)
        :for i :below (length wavefunction)
        :do (incf s (probability (aref wavefunction i)))
        :finally (return (sqrt (the (flonum 0) s)))))

(declaim (ftype (function (quantum-state) (flonum 0)) norm))
(defun-inlinable norm (wavefunction)
  "Compute the length/L2 norm of the wavefunction WAVEFUNCTION."
  (declare (inline probability psum))
  (sqrt (the (flonum 0) (psum #'probability wavefunction))))


(defun normalize-wavefunction (wavefunction &key length)
  "Normalize the wavefunction WAVEFUNCTION, making it a unit vector in the constituent Hilbert space.

If the length/norm of WAVEFUNCTION is known, it can be passed as the LENGTH parameter."
  (declare (type quantum-state wavefunction)
           (type (or null real) length)
           (inline norm))
  ;; Mutate the wavefunction.
  (let ((inv-norm (if (null length)
                      (/ (norm wavefunction))
                      (/ (flonum length)))))
    (declare (type (flonum 0) inv-norm))

    ;; Normalize the wavefunction
    (pdotimes (i (length wavefunction) wavefunction)
      (setf (aref wavefunction i) (* inv-norm (aref wavefunction i))))))

;;; This is intended to be a shorthand for testing.
(declaim (ftype (function (number &rest number) quantum-state) wf))
(defun wf (elt &rest elts)
  "Construct a wavefunction from the elements (ELT . ELTS)."
  (declare (dynamic-extent elts))
  (let ((n (1+ (length elts))))
    (assert (power-of-two-p n) () "The number of elements supplied to WF must be a power of two.")
    (let ((psi (make-lisp-cflonum-vector n)))
      (setf (aref psi 0) (cflonum elt))
      (loop :for i :from 1
            :for elt :in elts
            :do (setf (aref psi i) (cflonum elt))
            :finally (return (normalize-wavefunction psi))))))

(declaim (ftype (function (t) (simple-array flonum (*)))
                cumulative-distribution-function))
(defun cumulative-distribution-function (state)
  "Compute the CDF of a quantum state STATE. This is a vector C such that C_i = sum_{0 <= j <= i} Pr(j)."
  (check-type state quantum-state)
  (let* ((n (length state))
         (cdf (make-array (length state) :element-type 'flonum
                                         :initial-element (flonum 0))))
    (declare #.*optimize-dangerously-fast*
             (type alexandria:non-negative-fixnum n)
             (type (simple-array flonum (*)) cdf))
    (loop :with s :of-type flonum := (flonum 0)
          :for i :of-type amplitude-address :below n
          :do (incf s (probability (aref state i)))
              (setf (aref cdf i) s)
          :finally (return cdf))))

(declaim (inline gaussian-random-complex))
(defun gaussian-random-complex ()
  "Return a complex number with Gaussian-random real and imaginary parts."
  (multiple-value-bind (re im)
      (alexandria:gaussian-random)
    ;; NOTE: This type declaration is valid only because it is
    ;; specified by Alexandria's documentation. I could imagine
    ;; breakage happening here if Alexandria changed, though it
    ;; probably won't.
    (declare (type flonum re im))
    (complex re im)))

(defun randomize-wavefunction (wavefunction)
  "Randomize the elements of WAVEFUNCTION resulting in a valid complex unit vector."
  (declare (type quantum-state wavefunction))
  ;; Fill the vector with random Gaussian variates.
  (map-into wavefunction #'gaussian-random-complex)
  ;; Normalize.
  (normalize-wavefunction wavefunction))
