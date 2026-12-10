;;;; serial-kernels.lisp
;;;;
;;;; Author: Robert Smith

(in-package #:qvm)

;;; This file provides "kernels": gate application functions which
;;; are specialized either to the number of qubits of a dense
;;; operator, or to the structure of a sparse one. They're faster than
;;; the general methods of the QVM. On quantum states of fewer than
;;; *QUBITS-REQUIRED-FOR-PARALLELIZATION* qubits, kernels run serially;
;;; on larger ones, they divide their work among the workers of
;;; LPARALLEL:*KERNEL*.
;;;
;;; Note that kernels are not at all necessary in the QVM. The more
;;; general function APPLY-OPERATOR is capable of working with any
;;; number of qubits without the need of special macrology, and the
;;; QVM uses it for every operator when *AVAILABLE-KERNELS* is NIL.


;;;;;;;;;;;;;;;;;;;;;;;;;;; Amplitude Groups ;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; An operator on k qubits acts on groups of 2^k amplitudes whose
;;; addresses differ only in the bits of those qubits. A group is
;;; identified by its base address, in which those bits are zero, and
;;; kernels visit the groups in the order of their base addresses: the
;;; Ith group's base address is I with zero bits injected at the
;;; positions of the qubits. A range of consecutive groups is visited
;;; with one such injection, and a few logical operations per group.

(declaim (inline group-base-address))
(defun group-base-address (index mask)
  "Return the INDEX'th smallest non-negative integer whose bits that are set in MASK are zero."
  (declare (type alexandria:non-negative-fixnum index mask)
           #.*optimize-dangerously-fast*)
  (loop :until (zerop mask) :do
    ;; Inject a zero bit at the position of the lowest bit of MASK.
    (let ((low-bits (1- (logand mask (- mask)))))
      (declare (type alexandria:non-negative-fixnum low-bits))
      (setf index (logior (logand index low-bits)
                          (the alexandria:non-negative-fixnum
                               (ash (logandc2 index low-bits) 1)))
            mask (logand mask (1- mask)))))
  index)

(defmacro do-amplitude-groups ((address mask start end &optional (fixed 0)) &body body)
  "Execute BODY for each of the groups of amplitudes from the START'th (inclusive) to the END'th (exclusive) whose addresses differ in the bits of the non-negative integer MASK. ADDRESS is bound to the base address of each group, with the bits of FIXED, which must also be bits of MASK, set."
  (alexandria:with-gensyms (m f)
    (alexandria:once-only (start end)
      `(let* ((,m ,mask)
              (,f ,fixed)
              (,address (logior ,f (group-base-address ,start ,m))))
         (declare (type alexandria:non-negative-fixnum ,m ,f ,address))
         (loop :repeat (- ,end ,start) :do
           (progn ,@body)
           ;; Setting the bits of the mask makes the increment carry
           ;; over them to the next base address.
           (setf ,address (logior ,f (logandc2 (the alexandria:non-negative-fixnum
                                                     (1+ (logior ,address ,m)))
                                               ,m))))))))

(declaim (inline parallel-pieces))
(defun parallel-pieces (wavefunction)
  "Return the number of pieces into which to divide the work of applying an operator to the quantum state WAVEFUNCTION, for the workers of LPARALLEL:*KERNEL* to do concurrently. This is one piece per 2^(N - 1) amplitudes, where N is *QUBITS-REQUIRED-FOR-PARALLELIZATION*, up to the number of workers: dividing work costs time, so smaller pieces aren't worth it.

The work isn't divided (the result is 1) if WAVEFUNCTION has fewer than N qubits, if there isn't a kernel with several workers, or if this is called by one of them: a worker that waits for the work it hands out could keep it from being done."
  (declare (type quantum-state wavefunction))
  (let ((size (length wavefunction))
        (threshold *qubits-required-for-parallelization*))
    (if (and (<= (expt 2 threshold) size)
             lparallel:*kernel*
             (null (lparallel:kernel-worker-index)))
        (min (lparallel:kernel-worker-count)
             (ash size (- 1 threshold)))
        1)))

(defmacro with-group-ranges ((start end count &key (pieces 1)) &body body)
  "Execute BODY with START and END bound to the bounds of ranges of groups of amplitudes, which together cover the groups numbered from 0 (inclusive) to COUNT (exclusive). If the number PIECES is greater than one, BODY is executed for as many ranges as possible (up to that number) concurrently, by the workers of LPARALLEL:*KERNEL* and the calling thread. Otherwise, BODY is executed once, for all of the groups. Return NIL.

BODY appears twice in the expansion, so that the serial case doesn't allocate a closure."
  (alexandria:with-gensyms (n p)
    `(let ((,n ,count)
           (,p ,pieces))
       (declare (type alexandria:non-negative-fixnum ,n ,p))
       (if (< 1 (min ,n ,p))
           (call-on-ranges-in-parallel
            (lambda (,start ,end)
              (declare (type alexandria:non-negative-fixnum ,start ,end))
              ,@body
              nil)
            (subdivide ,n (min ,n ,p)))
           (let ((,start 0)
                 (,end ,n))
             (declare (type alexandria:non-negative-fixnum ,start ,end))
             ,@body))
       nil)))

(declaim (inline index-address-offset))
(defun index-address-offset (index qubits)
  "Return the offset, from the base address of its group, of the amplitude that an operator on the qubits QUBITS (a NAT-TUPLE) indexes by INDEX in its matrix: the sum of 2^Q over the qubits Q whose bits are one in INDEX. (Bit J of INDEX is that of the qubit (NAT-TUPLE-REF QUBITS J).)"
  (declare (type alexandria:non-negative-fixnum index)
           (type nat-tuple qubits)
           #.*optimize-dangerously-fast*)
  (let ((offset 0))
    (declare (type alexandria:non-negative-fixnum offset))
    (dotimes (j (nat-tuple-cardinality qubits) offset)
      (when (logbitp j index)
        (setf offset (logior offset (ash 1 (nat-tuple-ref qubits j))))))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; Dense Kernels ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmacro define-matrix-kernel (name num-qubits)
  "Define a function named NAME which has the lambda list

    (OP WF Q0 ... Qn-1 &OPTIONAL MASK FIXED)

which applies the gate OP (represented as a QUANTUM-OPERATOR) to the wavefunction WF (represented as a QUANTUM-STATE) with qubits Q0 ... Qn-1, where N = NUM-QUBITS, and Q0 corresponds to the least significant bit of the indexes of OP.

OP is applied to the groups of amplitudes whose addresses differ in the bits of MASK (by default, those of Q0 ... Qn-1), and whose base addresses have the bits of FIXED (by default, none) set. For example, adding 2^C to both MASK and FIXED applies OP wherever the qubit C is one.

This function mutates WF and is unsafe.
"
  (check-type name symbol)
  (check-type num-qubits (integer 1))
  (let* ((size (expt 2 num-qubits))
         (qubits (loop :for i :below num-qubits
                       :collect (alexandria:format-symbol nil "Q~D" i)))
         (qubit-bits (loop :for i :below num-qubits
                           :collect (alexandria:format-symbol nil "B~D" i)))
         (amplitude-indexes (loop :for i :below size
                                  :collect (alexandria:format-symbol nil "I~v,'0B" num-qubits i)))
         (amplitudes (loop :for i :below size
                           :collect (alexandria:format-symbol nil "A~v,'0B" num-qubits i)))
         (entries (loop :for row :below size
                        :collect (loop :for col :below size
                                       :collect (alexandria:format-symbol nil "M~D-~D" row col)))))
    `(defun ,name (op wf ,@qubits
                   &optional (mask (logior ,@(loop :for qubit :in qubits :collect `(ash 1 ,qubit))))
                             (fixed 0))
       ,(format nil "Apply a ~D-qubit~:P operator OP to the wavefunction WF on qubits ~{~A~^, ~}. MASK and FIXED restrict the amplitudes it is applied to, as described in DEFINE-MATRIX-KERNEL.

Note: This function is raw and unsafe. Pass bad data => get a crash."
                num-qubits
                qubits)
       (declare (type quantum-state wf)
                (type quantum-operator op)
                (type nat-tuple-element ,@qubits)
                (type alexandria:non-negative-fixnum mask fixed)
                ,*optimize-dangerously-fast*)
       (let ,(loop :for qubit :in qubits
                   :for qubit-bit :in qubit-bits
                   :collect `(,qubit-bit (ash 1 ,qubit)))
         (declare (type alexandria:non-negative-fixnum ,@qubit-bits))
         (with-group-ranges (start end (ash (length wf) (- (logcount mask)))
                             :pieces (parallel-pieces wf))
           ;; Load the matrix once per range of groups.
           (let ,(loop :for row :in entries
                       :for r :from 0
                       :append (loop :for entry :in row
                                     :for c :from 0
                                     :collect `(,entry (aref op ,r ,c))))
             (declare (type cflonum ,@(apply #'append entries)))
             (do-amplitude-groups (address mask start end fixed)
               (let ,(loop :for i :below size
                           :for amplitude-index :in amplitude-indexes
                           :collect `(,amplitude-index
                                      (+ address ,@(loop :for bit :below num-qubits
                                                         :for qubit-bit :in qubit-bits
                                                         :when (logbitp bit i)
                                                           :collect qubit-bit))))
                 (declare (type alexandria:non-negative-fixnum ,@amplitude-indexes))
                 (let ,(loop :for amplitude :in amplitudes
                             :for amplitude-index :in amplitude-indexes
                             :collect `(,amplitude (aref wf ,amplitude-index)))
                   (declare (type cflonum ,@amplitudes))
                   (setf ,@(loop :for amplitude-index :in amplitude-indexes
                                 :for row :in entries
                                 :collect `(aref wf ,amplitude-index)
                                 :collect `(+ ,@(loop :for amplitude :in amplitudes
                                                      :for entry :in row
                                                      :collect `(* ,amplitude ,entry)))))))))))
       wf)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;; AVX2 Kernels ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; QVMs built with the QVM-INTRINSICS feature on SBCL for x86-64 also
;;; have kernels for one and two qubits that use AVX2 and FMA
;;; instructions. Whether the processor supports those is determined
;;; when QVM is loaded, and again when a saved core starts, so that a
;;; QVM built on one machine runs correctly on another.

#+(and qvm-intrinsics qvm-avx2)
(progn
  (defun avx2-supported-p ()
    "Can this processor execute the AVX2 and FMA instructions that the AVX2 kernels use?"
    ;; The SBCL runtime determines at startup whether both the
    ;; processor and the operating system support AVX2.
    (let ((avx2 (sb-sys:find-foreign-symbol-address "avx2_supported"))
          (cpuid (find-symbol "%CPU-IDENTIFICATION" "SB-VM")))
      (and avx2
           (/= 0 (sb-sys:signed-sap-ref-32 (sb-sys:int-sap avx2) 0))
           ;; FMA is bit 12 of ECX for CPUID leaf 1. Processors with
           ;; AVX2 have it, so assume so if we can't check.
           (or (null cpuid)
               (not (fboundp cpuid))
               (logbitp 12 (nth-value 2 (funcall cpuid 1 0))))
           t)))

  (defvar *avx2-kernels* (avx2-supported-p)
    "Should the AVX2 kernels be used for dense operators on one or two qubits? By default, they are if the processor supports them.")

  (defun reset-avx2-kernels ()
    "Use the AVX2 kernels if and only if this processor supports them."
    (setf *avx2-kernels* (avx2-supported-p)))

  (pushnew 'reset-avx2-kernels sb-ext:*init-hooks*))

#+(and qvm-intrinsics qvm-avx2)
(defun avx2-apply-1q-operator (operator wavefunction q)
  "Apply the matrix operator OPERATOR to the amplitudes of WAVEFUNCTION specified by the qubit Q, using AVX2 and FMA instructions."
  (declare (inline qvm-intrinsics::2x2matrix-to-simd
                   qvm-intrinsics::matmul2-simd-indexed
                   qvm-intrinsics::vzeroupper)
           (type quantum-state wavefunction)
           (type quantum-operator operator)
           (type nat-tuple-element q)
           (optimize speed (safety 0) (debug 0) (space 0)))
  (let ((mask (ash 1 q)))
    (declare (type alexandria:non-negative-fixnum mask))
    (with-group-ranges (start end (half (length wavefunction))
                        :pieces (parallel-pieces wavefunction))
      ;; Load the matrix into registers.
      (multiple-value-bind (vyr vyi xzr xzi)
          (qvm-intrinsics::2x2matrix-to-simd (aref operator 0 0)
                                             (aref operator 0 1)
                                             (aref operator 1 0)
                                             (aref operator 1 1))
        (do-amplitude-groups (ai mask start end)
          (let ((bi (logior ai mask)))
            (multiple-value-bind (p0 p1)
                (qvm-intrinsics::matmul2-simd-indexed vyr vyi xzr xzi wavefunction ai bi)
              (setf (aref wavefunction ai) p0
                    (aref wavefunction bi) p1))))
        (qvm-intrinsics::vzeroupper))))
  wavefunction)

#+(and qvm-intrinsics qvm-avx2)
(defun avx2-apply-2q-operator (operator wavefunction q0 q1)
  "Apply the matrix operator OPERATOR to the amplitudes of WAVEFUNCTION specified by the qubits Q0 and Q1, using AVX2 and FMA instructions."
  (declare (inline qvm-intrinsics::2x4matrix-to-simd
                   qvm-intrinsics::matmul4-simd-half-indexed
                   qvm-intrinsics::vzeroupper)
           (type quantum-state wavefunction)
           (type quantum-operator operator)
           (type nat-tuple-element q0)
           (type nat-tuple-element q1)
           (optimize speed (safety 0) (debug 0) (space 0)))
  (let* ((q0-mask (ash 1 q0))
         (q1-mask (ash 1 q1))
         (mask (logior q0-mask q1-mask))
         (matrix-storage (sb-ext:array-storage-vector operator)))
    (declare (type alexandria:non-negative-fixnum q0-mask q1-mask mask)
             (type (simple-array cflonum (*)) matrix-storage))
    (macrolet ((aref-matrix (i j)
                 (let ((index (+ j (* 4 i))))
                   `(aref matrix-storage ,index))))
      (with-group-ranges (start end (floor (length wavefunction) 4)
                          :pieces (parallel-pieces wavefunction))
        ;; Load the matrix into registers once per range of groups,
        ;; rather than once per group: SBCL doesn't hoist loop
        ;; invariants.
        (multiple-value-bind (m0r m0i m1r m1i m2r m2i m3r m3i)
            (qvm-intrinsics::2x4matrix-to-simd (aref-matrix 0 0) (aref-matrix 0 1)
                                               (aref-matrix 0 2) (aref-matrix 0 3)
                                               (aref-matrix 1 0) (aref-matrix 1 1)
                                               (aref-matrix 1 2) (aref-matrix 1 3))
          (multiple-value-bind (m4r m4i m5r m5i m6r m6i m7r m7i)
              (qvm-intrinsics::2x4matrix-to-simd (aref-matrix 2 0) (aref-matrix 2 1)
                                                 (aref-matrix 2 2) (aref-matrix 2 3)
                                                 (aref-matrix 3 0) (aref-matrix 3 1)
                                                 (aref-matrix 3 2) (aref-matrix 3 3))
            (do-amplitude-groups (ai mask start end)
              (let* ((bi (logior ai q0-mask))
                     (ci (logior ai q1-mask))
                     (di (logior bi q1-mask)))
                ;; Compute all of the results before storing any.
                (multiple-value-bind (r0 r1)
                    (qvm-intrinsics::matmul4-simd-half-indexed m0r m0i m1r m1i m2r m2i m3r m3i
                                                               wavefunction ai bi ci di)
                  (multiple-value-bind (r2 r3)
                      (qvm-intrinsics::matmul4-simd-half-indexed m4r m4i m5r m5i m6r m6i m7r m7i
                                                                 wavefunction ai bi ci di)
                    (setf (aref wavefunction ai) r0
                          (aref wavefunction bi) r1
                          (aref wavefunction ci) r2
                          (aref wavefunction di) r3)))))
            (qvm-intrinsics::vzeroupper))))))
  wavefunction)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;; One Qubit ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

#-(and qvm-intrinsics qvm-avx2)
(define-matrix-kernel apply-1q-operator 1)

#+(and qvm-intrinsics qvm-avx2)
(progn
  (define-matrix-kernel portable-apply-1q-operator 1)

  (defun apply-1q-operator (op wf q0 &optional (mask (ash 1 q0)) (fixed 0))
    "Apply a 1-qubit operator OP to the wavefunction WF on qubit Q0, as described in DEFINE-MATRIX-KERNEL, with the AVX2 kernel if possible."
    (if (and *avx2-kernels* (= mask (ash 1 q0)))
        (avx2-apply-1q-operator op wf q0)
        (portable-apply-1q-operator op wf q0 mask fixed))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;; Two Qubits ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

#-(and qvm-intrinsics qvm-avx2)
(define-matrix-kernel apply-2q-operator 2)

#+(and qvm-intrinsics qvm-avx2)
(progn
  (define-matrix-kernel portable-apply-2q-operator 2)

  (defun apply-2q-operator (op wf q0 q1 &optional (mask (logior (ash 1 q0) (ash 1 q1))) (fixed 0))
    "Apply a 2-qubit operator OP to the wavefunction WF on qubits Q0, Q1, as described in DEFINE-MATRIX-KERNEL, with the AVX2 kernel if possible."
    (if (and *avx2-kernels* (= mask (logior (ash 1 q0) (ash 1 q1))))
        (avx2-apply-2q-operator op wf q0 q1)
        (portable-apply-2q-operator op wf q0 q1 mask fixed))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;; More Qubits ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-matrix-kernel apply-3q-operator 3)


;;;;;;;;;;;;;;;;;;;;;;;;;;; Monomial Kernels ;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; A monomial operator has exactly one nonzero entry in each row and
;;; column of its matrix: it is a permutation matrix times a diagonal
;;; one, like X, Y, Z, S, T, RZ, PHASE, CNOT, CZ, CPHASE, SWAP, ISWAP,
;;; CCNOT and CSWAP. Applying one just moves amplitudes and multiplies
;;; them by its entries, skipping those that it doesn't change.

(defun apply-monomial-operator (wf qubits lengths elements factors unit-factors-p)
  "Apply a monomial operator to the wavefunction WF on the qubits QUBITS (a NAT-TUPLE). The operator is represented by the cycles of its permutation, whose elements, which are indexes of the operator's matrix, are listed one cycle after another in the vector ELEMENTS. The vector LENGTHS has the lengths of the cycles. The amplitude of each element is multiplied by the corresponding entry of the vector FACTORS, and moved to the next element of its cycle, or to the first if it's the last one. (So a cycle of length one represents a diagonal entry.) If UNIT-FACTORS-P is true, all of the factors are one.

The amplitudes of matrix indexes that aren't elements of cycles are unchanged.

This function mutates WF and is unsafe."
  (declare (type quantum-state wf factors)
           (type nat-tuple qubits)
           (type (simple-array alexandria:array-index (*)) lengths elements)
           #.*optimize-dangerously-fast*)
  (let ((mask (index-address-offset (1- (ash 1 (nat-tuple-cardinality qubits))) qubits))
        (count (ash (length wf) (- (nat-tuple-cardinality qubits))))
        (pieces (parallel-pieces wf))
        (size (length elements)))
    (declare (type alexandria:non-negative-fixnum mask count size))
    (flet ((offset (i)
             (index-address-offset (aref elements i) qubits)))
      (declare (inline offset))
      (cond
        ((zerop size)
         nil)
        ;; One diagonal entry, as in Z, S, T, PHASE, CZ and CPHASE.
        ((= 1 size)
         (let ((o0 (offset 0)))
           (declare (type alexandria:non-negative-fixnum o0))
           (with-group-ranges (start end count :pieces pieces)
             (let ((f0 (aref factors 0)))
               (do-amplitude-groups (address mask start end)
                 (let ((i0 (+ address o0)))
                   (setf (aref wf i0) (* f0 (aref wf i0)))))))))
        ;; Two diagonal entries, as in RZ.
        ((and (= 2 size) (= 2 (length lengths)))
         (let ((o0 (offset 0))
               (o1 (offset 1)))
           (declare (type alexandria:non-negative-fixnum o0 o1))
           (with-group-ranges (start end count :pieces pieces)
             (let ((f0 (aref factors 0))
                   (f1 (aref factors 1)))
               (do-amplitude-groups (address mask start end)
                 (let ((i0 (+ address o0))
                       (i1 (+ address o1)))
                   (setf (aref wf i0) (* f0 (aref wf i0))
                         (aref wf i1) (* f1 (aref wf i1)))))))))
        ;; A transposition, as in X, CNOT, SWAP and CCNOT, or one with
        ;; phases, as in Y and ISWAP.
        ((and (= 2 size) (= 1 (length lengths)))
         (let ((o0 (offset 0))
               (o1 (offset 1)))
           (declare (type alexandria:non-negative-fixnum o0 o1))
           (if unit-factors-p
               (with-group-ranges (start end count :pieces pieces)
                 (do-amplitude-groups (address mask start end)
                   (rotatef (aref wf (+ address o0)) (aref wf (+ address o1)))))
               (with-group-ranges (start end count :pieces pieces)
                 (let ((f0 (aref factors 0))
                       (f1 (aref factors 1)))
                   (do-amplitude-groups (address mask start end)
                     (let* ((i0 (+ address o0))
                            (i1 (+ address o1))
                            (a0 (aref wf i0))
                            (a1 (aref wf i1)))
                       (setf (aref wf i1) (* f0 a0)
                             (aref wf i0) (* f1 a1)))))))))
        ;; Anything else.
        (t
         (let ((offsets (make-array size :element-type 'alexandria:non-negative-fixnum)))
           ;; The workers are done with OFFSETS when WITH-GROUP-RANGES
           ;; returns.
           (declare (dynamic-extent offsets))
           (dotimes (i size)
             (setf (aref offsets i) (offset i)))
           (with-group-ranges (start end count :pieces pieces)
             (do-amplitude-groups (address mask start end)
               (let ((first 0))
                 (declare (type alexandria:array-index first))
                 (loop :for length :of-type alexandria:array-index :across lengths :do
                   (let* ((last (+ first length -1))
                          (carry (aref wf (+ address (aref offsets last)))))
                     (declare (type alexandria:array-index last)
                              (type cflonum carry))
                     ;; Move the amplitudes along the cycle backwards,
                     ;; so that each is read before it's overwritten.
                     (loop :for i :of-type alexandria:array-index :from last :above first :do
                       (let ((amplitude (aref wf (+ address (aref offsets (1- i))))))
                         (declare (type cflonum amplitude))
                         (setf (aref wf (+ address (aref offsets i)))
                               (if unit-factors-p
                                   amplitude
                                   (* (aref factors (1- i)) amplitude)))))
                     (setf (aref wf (+ address (aref offsets first)))
                           (if unit-factors-p
                               carry
                               (* (aref factors last) carry)))
                     (setf first (1+ last)))))))))))
    wf))


;;;;;;;;;;;;;;;;;;;;;;;;; Available Kernels ;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar *available-kernels*
  (list (cons 1 'apply-1q-operator)
        (cons 2 'apply-2q-operator)
        (cons 3 'apply-3q-operator))
  "An association list of kernels for dense operators. The keys are integers representing number of qubits, and values are symbols designating function names corresponding to an operator whose lambda list is that described in DEFINE-MATRIX-KERNEL (without the optional arguments).

If this is NIL, no kernels are used at all, not even those for operators with special structure: the general function APPLY-OPERATOR applies every operator.")

(defun find-matrix-kernel (n)
  "Find a gate application kernel for a dense N-qubit operator."
  (check-type n (integer 1))
  (cdr (assoc n *available-kernels* :test #'=)))