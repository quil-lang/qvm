;;;; wavefunction-tests.lisp
;;;;
;;;; Author: Robert Smith

(in-package #:qvm-tests)

(deftest test-map-complement-one-qubit ()
  (flet ((invariant (n)
           (lambda (ig x)
             (declare (ignore ig))
             (is (not (logbitp n x))))))
    (loop :for i :below 8 :do
      (qvm::map-complement (invariant i) 8 (qvm::nat-tuple i)))))

(deftest test-map-complement-two-qubits ()
  (flet ((invariant (m n)
           (lambda (ig x)
             (declare (ignore ig))
             (is (and (not (logbitp m x))
                      (not (logbitp n x)))))))
    (loop :for i :below 8
          :for m := i
          :for n := (mod (* 2 i) 8) :do
            (when (= m n) (incf m))
            (qvm::map-complement (invariant m n) 8 (qvm::nat-tuple m n)))))

(deftest test-wavefunction-qubits ()
  "Test that WAVEFUNCTION-QUBITS works."
  (is (= 1 (qvm::wavefunction-qubits (make-vector 2))))
  (is (= 2 (qvm::wavefunction-qubits (make-vector 4))))
  (is (= 3 (qvm::wavefunction-qubits (make-vector 8))))
  (is (= 4 (qvm::wavefunction-qubits (make-vector 16)))))

(deftest test-copy-wavefunction ()
  "Test that COPY-WAVEFUNCTION works."
  (let ((wf1 (make-vector 1 1))
        (wf2 (make-vector 2 1 2))
        (wf4 (make-vector 4 1 2 3 4))
        (wf8 (make-vector 8 1 2 3 4 5 6 7 8))
        (d1 (make-vector 1))
        (d2 (make-vector 2))
        (d4 (make-vector 4))
        (d8 (make-vector 8)))
    (macrolet ((test-each-combo (sources destinations)
                 `(progn
                    ;; Try each src first.
                    ,@(loop :with copy := (gensym "COPY")
                            :for src :in sources
                            :collect `(let ((,copy (qvm:copy-wavefunction ,src)))
                                        (is (every #'= ,src ,copy))))

                    ;; Now each src/dst combo.
                    ,@(loop :with i := (gensym "I")
                            :for src :in sources
                            :append (loop :for dst :in destinations
                                          :collect `(progn
                                                      (qvm:copy-wavefunction ,src ,dst)
                                                      (is (loop :for ,i :below (min (length ,src)
                                                                                    (length ,dst))
                                                                :always (= (aref ,src ,i)
                                                                           (aref ,dst ,i))))))))))
      ;; No parallelization.
      (let ((qvm:*qubits-required-for-parallelization* 10))
        (test-each-combo (wf1 wf2 wf4 wf8) (d1 d2 d4 d8)))

      ;; A lot of parallelization
      (let ((qvm:*qubits-required-for-parallelization* 0))
        (test-each-combo (wf1 wf2 wf4 wf8) (d1 d2 d4 d8))))))

(deftest test-apply-matrix-operator-checks-arguments ()
  "An operator must act on as many distinct qubits of the wavefunction as it was made for."
  (flet ((operator (name)
           (qvm::magicl-matrix-to-quantum-operator
            (quil:gate-matrix (quil:gate-definition-to-gate (quil:lookup-standard-gate name))))))
    (let ((wf (qvm::make-lisp-cflonum-vector 4)))
      (setf (aref wf 0) (qvm::cflonum 1))
      (signals error (qvm:apply-matrix-operator (operator "X") wf (qvm::nat-tuple 0 1)))
      (signals error (qvm:apply-matrix-operator (operator "CNOT") wf (qvm::nat-tuple 0)))
      (signals error (qvm:apply-matrix-operator (operator "CNOT") wf (qvm::nat-tuple 1 1)))
      (signals error (qvm:apply-matrix-operator (operator "X") wf (qvm::nat-tuple 2)))
      ;; A single amplitude represents no qubits.
      (signals error (qvm:apply-matrix-operator (operator "X") (make-vector 1 1) (qvm::nat-tuple 0)))
      (qvm:apply-matrix-operator (operator "X") wf (qvm::nat-tuple 1))
      (is (double-float= 1 (qvm:probability (aref wf 2)) 1d-14)))))

(defun reference-apply-operator (matrix wavefunction qubits)
  "Return the result of applying the square matrix MATRIX to the vector WAVEFUNCTION on the qubits QUBITS, a list of qubit indexes in Quil's order (the first one is the most significant bit of the matrix's indexes), computed by explicit summation."
  (let* ((bits (reverse qubits))
         (size (expt 2 (length qubits)))
         (result (make-vector (length wavefunction))))
    (dotimes (address (length wavefunction) result)
      (let ((row 0))
        (loop :for q :in bits
              :for j :from 0
              :when (logbitp q address)
                :do (setf row (logior row (ash 1 j))))
        (dotimes (col size)
          (let ((source address))
            (loop :for q :in bits
                  :for j :from 0
                  :do (setf source (dpb (ldb (byte 1 j) col) (byte 1 q) source)))
            (setf (aref result address)
                  (+ (aref result address)
                     (* (aref matrix row col) (aref wavefunction source))))))))))

(defun random-cflonum ()
  (complex (- (random 2d0) 1d0) (- (random 2d0) 1d0)))

(defun random-state-vector (num-qubits)
  "A vector of 2^NUM-QUBITS random amplitudes, not normalized."
  (map-into (make-vector (expt 2 num-qubits)) #'random-cflonum))

(defun random-matrix (num-qubits)
  "Return a square matrix of random complex entries acting on NUM-QUBITS qubits."
  (let* ((size (expt 2 num-qubits))
         (matrix (qvm::make-matrix size)))
    (dotimes (i size matrix)
      (dotimes (j size)
        (setf (aref matrix i j) (random-cflonum))))))

(defun max-difference (u v)
  (loop :for x :across u
        :for y :across v
        :maximize (abs (- x y))))

(deftest test-apply-matrix-operator-matches-reference ()
  "Dense operators are applied like explicit summation does, on any qubits, serially and in parallel."
  (let ((*random-state* (sb-ext:seed-random-state 2718)))
    (dotimes (trial 24)
      (let* ((k (+ 1 (random 4)))
             (n (+ k (random 3)))
             (qubits (subseq (alexandria:shuffle (alexandria:iota n)) 0 k))
             (matrix (random-matrix k))
             (wf (random-state-vector n))
             (expected (reference-apply-operator matrix wf qubits)))
        (dolist (threshold '(30 1))
          (let ((qvm:*qubits-required-for-parallelization* threshold))
            (dolist (kernels (list qvm::*available-kernels* nil))
              (let ((qvm::*available-kernels* kernels)
                    (result (copy-seq wf)))
                (qvm:apply-matrix-operator matrix result (apply #'qvm::nat-tuple qubits))
                (is (> 1d-12 (max-difference expected result)))))))))))
