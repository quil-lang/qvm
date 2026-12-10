;;;; serial-kernels.lisp
;;;;
;;;; Author: Robert Smith

(in-package #:qvm)

;;; This file provides "kernels": gate application functions which
;;; are specialized to the number of qubits of a dense operator.
;;; They're faster than the general methods of the QVM. On quantum
;;; states of fewer than *QUBITS-REQUIRED-FOR-PARALLELIZATION* qubits,
;;; kernels run serially; on larger ones, they divide their work among
;;; the workers of LPARALLEL:*KERNEL*.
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

(defmacro do-amplitude-groups ((address mask start end) &body body)
  "Execute BODY for each of the groups of amplitudes from the START'th (inclusive) to the END'th (exclusive) whose addresses differ in the bits of the non-negative integer MASK, with ADDRESS bound to the base address of each group."
  (alexandria:with-gensyms (m)
    (alexandria:once-only (start end)
      `(let* ((,m ,mask)
              (,address (group-base-address ,start ,m)))
         (declare (type alexandria:non-negative-fixnum ,m ,address))
         (loop :repeat (- ,end ,start) :do
           (progn ,@body)
           ;; Setting the bits of the mask makes the increment carry
           ;; over them to the next base address.
           (setf ,address (logandc2 (the alexandria:non-negative-fixnum
                                         (1+ (logior ,address ,m)))
                                    ,m)))))))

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


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; Dense Kernels ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmacro define-matrix-kernel (name num-qubits)
  "Define a function named NAME which has the lambda list

    (OP WF Q0 ... Qn-1)

which applies the gate OP (represented as a QUANTUM-OPERATOR) to the wavefunction WF (represented as a QUANTUM-STATE) with qubits Q0 ... Qn-1, where N = NUM-QUBITS, and Q0 corresponds to the least significant bit of the indexes of OP.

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
    `(defun ,name (op wf ,@qubits)
       ,(format nil "Apply a ~D-qubit~:P operator OP to the wavefunction WF on qubits ~{~A~^, ~}.

Note: This function is raw and unsafe. Pass bad data => get a crash."
                num-qubits
                qubits)
       (declare (type quantum-state wf)
                (type quantum-operator op)
                (type nat-tuple-element ,@qubits)
                ,*optimize-dangerously-fast*)
       (let* (,@(loop :for qubit :in qubits
                      :for qubit-bit :in qubit-bits
                      :collect `(,qubit-bit (ash 1 ,qubit)))
              (mask (logior ,@qubit-bits)))
         (declare (type alexandria:non-negative-fixnum mask ,@qubit-bits))
         (with-group-ranges (start end (ash (length wf) (- ,num-qubits))
                             :pieces (parallel-pieces wf))
           ;; Load the matrix once per range of groups.
           (let ,(loop :for row :in entries
                       :for r :from 0
                       :append (loop :for entry :in row
                                     :for c :from 0
                                     :collect `(,entry (aref op ,r ,c))))
             (declare (type cflonum ,@(apply #'append entries)))
             (do-amplitude-groups (address mask start end)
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
                   qvm-intrinsics::matmul2-simd)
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
                (qvm-intrinsics::matmul2-simd vyr vyi xzr xzi
                                              (aref wavefunction ai)
                                              (aref wavefunction bi))
              (setf (aref wavefunction ai) p0
                    (aref wavefunction bi) p1)))))))
  wavefunction)

#+(and qvm-intrinsics qvm-avx2)
(defun avx2-apply-2q-operator (operator wavefunction q0 q1)
  "Apply the matrix operator OPERATOR to the amplitudes of WAVEFUNCTION specified by the qubits Q0 and Q1, using AVX2 and FMA instructions."
  (declare (inline qvm-intrinsics::2x4matrix-to-simd
                   qvm-intrinsics::matmul4-simd-half)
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
                     (di (logior bi q1-mask))
                     (a0 (aref wavefunction ai))
                     (a1 (aref wavefunction bi))
                     (a2 (aref wavefunction ci))
                     (a3 (aref wavefunction di)))
                (multiple-value-bind (r0 r1)
                    (qvm-intrinsics::matmul4-simd-half m0r m0i m1r m1i m2r m2i m3r m3i a0 a1 a2 a3)
                  (setf (aref wavefunction ai) r0
                        (aref wavefunction bi) r1))
                (multiple-value-bind (r2 r3)
                    (qvm-intrinsics::matmul4-simd-half m4r m4i m5r m5i m6r m6i m7r m7i a0 a1 a2 a3)
                  (setf (aref wavefunction ci) r2
                        (aref wavefunction di) r3)))))))))
  wavefunction)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;; One Qubit ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

#-(and qvm-intrinsics qvm-avx2)
(define-matrix-kernel apply-1q-operator 1)

#+(and qvm-intrinsics qvm-avx2)
(progn
  (define-matrix-kernel portable-apply-1q-operator 1)

  (defun apply-1q-operator (op wf q0)
    "Apply a 1-qubit operator OP to the wavefunction WF on qubit Q0, as described in DEFINE-MATRIX-KERNEL, with the AVX2 kernel if possible."
    (if *avx2-kernels*
        (avx2-apply-1q-operator op wf q0)
        (portable-apply-1q-operator op wf q0))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;; Two Qubits ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

#-(and qvm-intrinsics qvm-avx2)
(define-matrix-kernel apply-2q-operator 2)

#+(and qvm-intrinsics qvm-avx2)
(progn
  (define-matrix-kernel portable-apply-2q-operator 2)

  (defun apply-2q-operator (op wf q0 q1)
    "Apply a 2-qubit operator OP to the wavefunction WF on qubits Q0, Q1, as described in DEFINE-MATRIX-KERNEL, with the AVX2 kernel if possible."
    (if *avx2-kernels*
        (avx2-apply-2q-operator op wf q0 q1)
        (portable-apply-2q-operator op wf q0 q1))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;; More Qubits ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-matrix-kernel apply-3q-operator 3)


;;;;;;;;;;;;;;;;;;;;;;;;; Available Kernels ;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar *available-kernels*
  (list (cons 1 'apply-1q-operator)
        (cons 2 'apply-2q-operator)
        (cons 3 'apply-3q-operator))
  "An association list of kernels for dense operators. The keys are integers representing number of qubits, and values are symbols designating function names corresponding to an operator whose lambda list is that described in DEFINE-MATRIX-KERNEL.

If this is NIL, the general function APPLY-OPERATOR applies every operator.")

(defun find-matrix-kernel (n)
  "Find a gate application kernel for a dense N-qubit operator."
  (check-type n (integer 1))
  (cdr (assoc n *available-kernels* :test #'=)))