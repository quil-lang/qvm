;;;; linear-algebra.lisp
;;;;
;;;; Author: Robert Smith

(in-package #:qvm)

;;; Quantum State & Operator Representation

(deftype quantum-state (&optional (n '*))
  "A representation of a quantum state. This will have a power-of-2 length."
  `(simple-array cflonum (,n)))

(defun octets-required-for-qubits (n)
  "The number of octets required to represent a state of N qubits."
  (* (expt 2 n) +octets-per-cflonum+))

(defun octets-required-for-quantum-state (state)
  "The number of octets reqquired to represent a given quantum state."
  (check-type state quantum-state)
  (* +octets-per-cflonum+ (length state)))

(deftype quantum-operator (&optional (n '*))
  "A representation of an operator on a quantum state. This will be a unitary square matrix where each dimension is a power-of-two."
  `(simple-array cflonum (,n ,n)))

(declaim (ftype (function (fixnum &rest number) quantum-operator) make-matrix))
(defun make-matrix (size &rest elements)
  "Make a SIZE x SIZE complex matrix whose elements are ELEMENTS. Each of ELEMENTS must be able to be coerced into a CFLONUM."
  (declare (dynamic-extent elements))
  (loop :with matrix := (make-array (list size size)
                                    :element-type 'cflonum
                                    :initial-element (cflonum 0))
        :for i :from 0
        :for raw-element :in elements
        :for element #-allegro :of-type #-allegro cflonum := (cflonum raw-element)
        :do (setf (row-major-aref matrix i) element)
        :finally (return matrix)))

(defun magicl-matrix-to-quantum-operator (m)
  "Convert a MAGICL matrix M to a QUANTUM-OPERATOR."
  (check-type m magicl:matrix)
  (let* ((rows (magicl:nrows m))
         (cols (magicl:ncols m))
         (op   (make-matrix rows cols)))
    (dotimes (r rows op)
      (dotimes (c cols)
        (setf (aref op r c) (cflonum (magicl:tref m r c)))))))


;;; Quantum Operator Operations/Manipulations

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun matrix-multiply-code (n matrix column result)
    "Generate code to compute the product of the N x N complex matrix (represented as a square array of CFLONUMs) and a length-N complex column vector (represented as a CFLONUM vector)."
    (check-type n unsigned-byte)
    (check-type matrix symbol)
    (check-type column symbol)
    (check-type result symbol)
    `(let ((element (cflonum 0)))
       (declare (type cflonum element))
       ,@(loop :for i :below n
               :append `((setf element (cflonum 0))
                         ,@(loop :for j :below n
                                 :collect `(incf element (* (aref ,matrix ,i ,j)
                                                            (aref ,column ,j))))
                         (setf (aref ,result ,i) element)))
       nil)))

(defmacro define-matmul (name size)
  "Define a matrix multiplier function named NAME for square matrices operating on vectors of length SIZE. The defined function will take three arguments:

    1. MATRIX: An object of type QUANTUM-OPERATOR, the multiplier.
    2. COLUMN: An object of type QUANTUM-STATE, the vector being multipled.
    3. RESULT: An object of type QUANTUM-STATE, where the result is deposited.

The function will just return NIL, and modify the contents of RESULT."
  (check-type name symbol)
  (check-type size unsigned-byte)
  (alexandria:with-gensyms (matrix column result)
    `(progn
       (declaim (ftype (function ((quantum-operator ,size)
                                  (quantum-state ,size)
                                  (quantum-state ,size))
                                 null)
                       ,name))
       (defun-inlinable ,name (,matrix ,column ,result)
         (declare (type (quantum-operator ,size) ,matrix)
                  (type (quantum-state ,size) ,column)
                  (type (quantum-state ,size) ,result)
                  ,*optimize-dangerously-fast*)
         ,(matrix-multiply-code size matrix column result)))))

(define-matmul matmul2 2)
(define-matmul matmul4 4)
(define-matmul matmul8 8)

(defun matrix-multiply (matrix column)
  "Compute the product of the complex matrix (represented as a square array of CFLONUMs) and a complex vector (represented as a CFLONUM vector) in-place."
  (declare (type quantum-operator matrix)
           (type quantum-state column)
           #.*optimize-dangerously-fast*)
  (assert (= (array-dimension matrix 0)
             (array-dimension matrix 1))
          (matrix)
          "The given matrix isn't square.")
  (assert (= (array-dimension matrix 0)
             (length column))
          (matrix column)
          "The given matrix and column vector don't have compatible dimensions.")
  (let* ((matrix-size (array-dimension matrix 0))
         (result (make-lisp-cflonum-vector matrix-size)))
    (declare (type quantum-state result)
             (dynamic-extent result))
    ;; Perform the multiplication.
    (case matrix-size
      ((2) (matmul2 matrix column result))
      ((4) (matmul4 matrix column result))
      ((8) (matmul8 matrix column result))
      (otherwise
       (dotimes (i matrix-size)
         (let ((element (cflonum 0)))
           (declare (type cflonum element))
           (dotimes (j matrix-size)
             (incf element (* (aref matrix i j) (aref column j))))
           (setf (aref result i) element)))))

    ;; Put RESULT back into the column vector.
    (replace column result)

    ;; Return the modified column.
    column))

(defun tr (M)
  "Compute the trace of M."
  (declare (type quantum-operator M))
  (loop :for i :below (array-dimension M 0) :sum (aref M i i)))

(defun dagger (M)
  "Compute the Hermitian transpose of M in-place."
  (declare (type quantum-operator M))
  (loop :for i :below (array-dimension M 0) :do
    (loop :for j :to i :do
      (psetf (aref M i j) (conjugate (aref M j i))
             (aref M j i) (conjugate (aref M i j)))))
  M)

(defun compose-operators (A B)
  "Compute the product of the matrices A and B."
  (declare (type (simple-array cflonum (* *)) A B))
  (destructuring-bind (m n) (array-dimensions A)
    (let* ((l (array-dimension B 1))
           (result (make-array (list m l) :element-type 'cflonum)))
      (loop :for i :below m :do
        (loop :for k :below l :do
          (loop :for j :below n :do
            (incf (aref result i k)
                  (* (aref A i j)
                     (aref B j k))))))
      result)))

(defun outer-multiply (u v)
  "Compute the outer product of two equally-sized column vectors U and V (specifically UV^dagger)."
  (declare (type quantum-state u v))
  (assert (= (length u) (length v)))
  (let* ((len (length u))
         (result (make-matrix len)))
    (dotimes (r len result)
      (dotimes (c len)
        (setf (aref result r c)
              (* (aref u r)
                 (conjugate (aref v c))))))))

(defun kronecker-multiply (A B)
  "Compute the Kronecker product of matrices A and B."
  (declare (type (simple-array cflonum (* *)) A B))
  (destructuring-bind (m n) (array-dimensions A)
    (destructuring-bind (p q) (array-dimensions B)
      (let ((result (make-array (list (* m p) (* n q))
                                :element-type 'cflonum)))
        (dotimes (i m result)
          (dotimes (j n)
            (let ((Aij (aref A i j))
                  (y (* i p))
                  (x (* j q)))
              (loop :for u :below p :do
                (loop :for v :below q :do
                  (setf (aref result (+ y u) (+ x v))
                        (* Aij (aref B u v))))))))))))

;;; Superoperators 

;;; Ordinary gates, as well as user-specified "Kraus operators" in
;;; SUPEROPERATOR-DEFINITIONS, can represented by a SUPEROPERATOR
;;; type. The quil syntax for specifying superoperators is done
;;; through pragmas where a user may specify a
;;; "SUPEROPERATOR-DEFINTION" on a gate and a specific set of
;;; qubits. During the QVM evaluation, such a user defined
;;; SUPEROPERATOR definition will replace the usual gate.
;;;
;;; The primary difference between the DENSITY-MATRIX-STATE's
;;; superoperator application and the PURE-STATE's is that application
;;; of a superoperator to a DENSITY-MATRIX-STATE is completely
;;; deterministic and "folds all of the noisy" into the density
;;; matrix, whereas the application to a PURE-STATE is
;;; nondeterministic and tracks only a specific realization of the
;;; gate noise in a stochastic process.

(defstruct (kraus-snapshot (:constructor make-kraus-snapshot (sources operators)))
  "The original matrix objects of a validated Kraus map and independent copies of their values."
  (sources nil :read-only t)
  (operators nil :read-only t))

(defstruct (prepared-channel (:constructor make-prepared-channel (snapshot components density trajectory)))
  "A first-class channel with its component gates and ready-to-apply actions. All fields are immutable so the channel can be shared between QVMs."
  (snapshot nil :read-only t)
  (components nil :read-only t)
  (density nil :read-only t)
  (trajectory nil :read-only t))

(adt:defdata superoperator
  "Representation of a linear operator on density operators."
  ;; Let ' mean † aka conjugate transpose.
  ;;
  ;; ρ ↦ U ρ U'
  (single-kraus quil:gate)
  ;; ρ ↦ ∑ᵢ Aᵢ ρ Aᵢ'
  (kraus-list list)
  (prepared-kraus-list prepared-channel))

(defun ensure-superoperator (mat)
  "Converts a magicl matrix MAT into a SINGLE-KRAUS SUPEROPERATOR."
  (etypecase mat
    (superoperator mat)
    (quil:gate (single-kraus mat))
    (magicl:matrix (single-kraus 
                    (make-instance 'quil:simple-gate
                                   :name (string (gensym "KRAUS-TEMP"))
                                   :matrix mat)))))

(defun superoperator-to-component-matrices (sop)
  "Convert SOP into a MAGICL:MATRIX or a LIST of them."
  (adt:match superoperator sop
    ((single-kraus U)
     (quil:gate-matrix U))
    ((kraus-list list)
     (mapcar #'superoperator-to-component-matrices list))
    ((prepared-kraus-list plan)
     (copy-list (kraus-snapshot-sources (prepared-channel-snapshot plan))))))

(defun same-kraus-matrices-p (matrices operators)
  "Do the current MAGICL MATRICES match the native operator snapshots in OPERATORS?"
  (and (= (length matrices) (length operators))
       (loop :for m :in matrices
             :for op :of-type quantum-operator :in operators
             :for d := (array-dimension op 0)
             :always (and (typep m 'magicl:matrix)
                          (= d (magicl:nrows m) (magicl:ncols m))
                          (loop :for i :below d
                                :always (loop :for j :below d
                                              :always (= (aref op i j)
                                                         (magicl:tref m i j))))))))

(defun cached-kraus-data (cache key matrices build)
  "Return the action for MATRICES under KEY in a state's private CACHE.
If a parameter or a matrix has changed, call BUILD on fresh native copies."
  (let ((entry (gethash key cache)))
    (cond
      ((and entry (same-kraus-matrices-p matrices (car entry))) (cdr entry))
      (t
       (let* ((ops (mapcar #'magicl-matrix-to-quantum-operator matrices))
              (value (funcall build ops)))
         (setf (gethash key cache) (cons ops value))
         value)))))

(defun kraus-gate-matrix (gate parameters)
  "Resolve GATE with its numeric PARAMETERS, checking the arity of static gates."
  (when (typep gate '(or quil:simple-gate quil:permutation-gate))
    (assert (null parameters) (parameters) "Parameters don't make sense for simple gates."))
  (apply #'quil:gate-matrix gate parameters))

(defun density-kraus-matrices (gate parameters dimension)
  "Return the Kraus matrices for GATE in application order. An empty map acts as the identity of size DIMENSION."
  (etypecase gate
    (quil:gate (list (kraus-gate-matrix gate parameters)))
    (superoperator
     (adt:match superoperator gate
       ((single-kraus u) (list (kraus-gate-matrix u parameters)))
       ((prepared-kraus-list plan)
        (loop :for k :in (prepared-channel-components plan)
              :append (density-kraus-matrices k parameters dimension)))
       ((kraus-list ks)
        (cond
          ((endp ks) ; An empty Kraus list denotes the identity map.
           (list (magicl:eye dimension :type '(complex double-float))))
          (t (loop :for k :in ks :append (density-kraus-matrices k parameters dimension)))))))))

(defun make-density-action (operators)
  "Prepare OPERATORS for row-major density evolution, keeping their row and column factors separate when that costs less than a single matrix multiply."
  (let ((d (array-dimension (first operators) 0)))
    (unless (every (lambda (k) (= d (array-dimension k 0) (array-dimension k 1))) operators)
      (error "All Kraus operators must have matching dimensions."))
    (cond
      ;; Per density element the full matrix costs D² multiplies, versus
      ;; 2D for each Kraus pair. Prefer the 2q/3q kernels on a tie, and
      ;; never materialize the 16^k entries of a wider supermatrix.
      ((or (> d 8) (and (>= d 4) (<= (* 2 (length operators)) d)))
       (loop :for op :of-type quantum-operator :in operators
             :for conjugate := (make-matrix d)
             :do (dotimes (i (array-total-size op))
                   (setf (row-major-aref conjugate i) (conjugate (row-major-aref op i))))
             :collect (cons op conjugate)))
      (t
       (let ((result (make-matrix (* d d))))
         ;; Row-major vectorization: vec(K rho K†) = (K ⊗ K*) vec(rho).
         (dolist (k operators result)
           (declare (type quantum-operator k))
           (dotimes (i d)
             (dotimes (j d)
               (let ((kij (aref k i j)))
                 (dotimes (u d)
                   (dotimes (v d)
                     (incf (aref result (+ (* i d) u) (+ (* j d) v))
                           (* kij (conjugate (aref k u v)))))))))))))))

(defstruct trajectory-action
  "Kraus operators and either their branch effects or their fixed probabilities and normalized unitaries."
  operators effects unitaries cdf)

(defun kraus-effect (k)
  "Compute K†K in the precision used by the state vector."
  (declare (type quantum-operator k) #.*optimize-dangerously-fast*)
  (let* ((d (array-dimension k 0))
         (effect (make-matrix d)))
    (dotimes (i d effect)
      (dotimes (j (1+ i))
        (let ((sum (cflonum 0)))
          (dotimes (r d)
            (incf sum (* (conjugate (aref k r i)) (aref k r j))))
          (setf (aref effect i j) sum
                (aref effect j i) (conjugate sum)))))))

(defun scalar-effect-weight (effect)
  "If EFFECT is a scalar times the identity, up to roundoff, return its weight."
  (declare (type quantum-operator effect))
  (let* ((d (array-dimension effect 0))
         (p (realpart (aref effect 0 0)))
         (epsilon (* 8 d double-float-epsilon p)))
    ;; Compare relative to the branch's own weight: a rare projector isn't
    ;; a scaled unitary merely because all its entries are small.
    (and (not (minusp p))
         (loop :for i :below d
               :always (loop :for j :below d
                             :always (<= (abs (- (aref effect i j) (if (= i j) p 0)))
                                         epsilon)))
         p)))

(defun normalized-kraus-operator (op p)
  "Return OP scaled by the reciprocal square root of its branch probability P."
  (declare (type quantum-operator op) (type flonum p))
  (if (= 1 p) op
      (let ((scaled (make-matrix (array-dimension op 0)))
            (scale (/ (sqrt p))))
        (dotimes (i (array-total-size op) scaled)
          (setf (row-major-aref scaled i) (* scale (row-major-aref op i)))))))

(defun prepare-trajectory-action (operators)
  "Precompute the matrices used to select a Kraus branch. When branch weights are state-independent, also prepare their cumulative probabilities and unitaries."
  (when (endp operators) (error "A trajectory needs at least one Kraus operator."))
  (let* ((ops (coerce operators 'simple-vector))
         (effects (map 'simple-vector #'kraus-effect ops))
         (weights (map 'list #'scalar-effect-weight effects)))
    (cond
      ((and (every #'numberp weights) (some #'plusp weights))
       (let ((cdf (make-array (length ops) :element-type 'flonum))
             (sum 0d0))
         (loop :for p :in weights :for i :from 0 :do (setf (aref cdf i) (incf sum p)))
         (make-trajectory-action
          :operators ops :cdf cdf
          :unitaries (map 'simple-vector (lambda (op p)
                                          (if (zerop p) op (normalized-kraus-operator op p)))
                          ops weights))))
      (t (make-trajectory-action :operators ops :effects effects)))))

(defgeneric conjugate-entrywise (gate)
  (:documentation "Construct a new gate from GATE with corresponding matrix entries conjugated.")
  (:method ((gate quil:simple-gate))
    (make-instance 'quil:simple-gate
                   :name (concatenate 'string (quil:gate-name gate) "*")
                   :matrix (magicl:map #'conjugate (quil:gate-matrix gate))))
  (:method ((gate quil:permutation-gate))
    (make-instance 'quil:permutation-gate
                   :name (concatenate 'string (quil:gate-name gate) "*")
                   :permutation (quil:permutation-gate-permutation gate)))
  (:method ((gate quil:parameterized-gate))
    (make-instance 'quil:parameterized-gate
                   :name (concatenate 'string (quil:gate-name gate) "*")
                   :dimension (quil:gate-dimension gate)
                   :matrix-function #'(lambda (&rest parameters)
                                        (magicl:map #'conjugate
                                                    (apply #'quil:gate-matrix gate parameters)))))
  ;; Other gates, such as those with modifiers, are conjugated by way
  ;; of their matrices, whether or not they take parameters.
  (:method ((gate quil:gate))
    (make-instance 'quil:parameterized-gate
                   :name (concatenate 'string (or (quil:gate-name gate) "") "*")
                   :dimension (quil:gate-dimension gate)
                   :matrix-function #'(lambda (&rest parameters)
                                        (magicl:map #'conjugate
                                                    (apply #'quil:gate-matrix gate parameters))))))
