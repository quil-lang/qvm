;;;; measurement.lisp
;;;;
;;;; Author: Robert Smith

(in-package #:qvm)

(defgeneric force-measurement (measured-value qubit state excited-probability)
  (:documentation "Manipulate the STATE as to force the QUBIT in STATE to collapse to the MEASURED-VALUE. EXCTIED-PROBABILITY is the probability that the specified QUBIT measures to |1>, regardless of the MEASURED-VALUE it is being forced to."))

(defmethod force-measurement (measured-value qubit (state pure-state) excited-probability)
  "Force the quantum system of the PURE-STATE STATE to have the qubit QUBIT collapse/measure to MEASURED-VALUE. Modify the amplitudes of all other qubits accordingly. EXCITED-PROBABILITY should be the probability that QUBIT measured to |1>, regardless of what it's being forced as.
"
  (declare #.*optimize-dangerously-fast*
           (type bit measured-value)
           (type (flonum 0) excited-probability)
           (type nat-tuple-element qubit))
  (let* ((wavefunction (state-elements state))
         (annihilated-state (- 1 measured-value))
         (inv-norm (if (zerop annihilated-state)
                       (/ (sqrt excited-probability))
                       (/ (sqrt (- (flonum 1) excited-probability))))))

    (declare (type quantum-state wavefunction)
             (type bit annihilated-state)
             (type (flonum 0) inv-norm))
    ;; Here we step through all of the wavefunction amplitudes,
    ;; simultaneously doing the projection ( psi[i] = 0 ) and the
    ;; wavefunction renormalization ( psi[i] *= inv-norm ).
    (if (<= *qubits-required-for-parallelization* (num-qubits state))
        (lparallel:pdotimes (i (length wavefunction))
          (declare (type amplitude-address i))
          (if (= annihilated-state (ldb (byte 1 qubit) i))
              (setf (aref wavefunction i) (cflonum 0))
              (setf (aref wavefunction i) (* inv-norm (aref wavefunction i)))))
        (dotimes (i (length wavefunction))
          (declare (type amplitude-address i))
          (if (= annihilated-state (ldb (byte 1 qubit) i))
              (setf (aref wavefunction i) (cflonum 0))
              (setf (aref wavefunction i) (* inv-norm (aref wavefunction i)))))))
  ;; Return the STATE.
  state)

(defmethod force-measurement (measured-value qubit (state density-matrix-state) 
                              excited-probability)
  "Force the density-matrix-state STATE to have the qubit QUBIT collapse/measure to MEASURED-VALUE. Modify the density matrix appropriately.EXCITED-PROBABILITY should be the probability that QUBIT measured to |1>, regardless of what it's being forced as.
"
  ;; A measurement of qubit i corresponds to roughly this:
  ;; If outcome = 0, set rows/columns corresponding to i = 1 to zero
  ;; If outcome = 1, set rows/columns corresponding to i = 0 to zero

  ;; The normalization condition on the density matrix is that the
  ;; diagonal entries sum to 1, so we have to rescale the remaining
  ;; nonzero entries. This is easier than the wavefunction case, where
  ;; the normalization condition is that the sum of squares is 1.
  (let* ((annihilated-state (- 1 measured-value))
         (inv-norm (if (zerop annihilated-state)
                       (/ excited-probability)
                       (/ (- (flonum 1) excited-probability))))
         (num-qubits (num-qubits state))
         (vec-density (state-elements state)))
    (pdotimes (k (length vec-density) state)
      ;; Check whether the row or column index refers to an annihilated state
      (if (or (= annihilated-state (ldb (byte 1 qubit) k))
              (= annihilated-state (ldb (byte 1 (+ qubit num-qubits)) ; in the above parlance, a "ghost" qubit
                                        k)))
          (setf (aref vec-density k) (cflonum 0))
          (setf (aref vec-density k)
                (* inv-norm (aref vec-density k)))))))

(defgeneric force-measurements (outcome mask state)
  (:documentation "Collapse the qubits of STATE that are selected by the bit mask MASK to the values of the corresponding bits of the basis state OUTCOME, as if they had been measured with those results, and renormalize STATE, unless the results have probability zero. Return STATE."))

(defmethod force-measurements (outcome mask (state pure-state))
  (let* ((wavefunction (state-elements state))
         (outcome (logand outcome mask))
         (measured-qubits (loop :for q :below (num-qubits state)
                                :when (logbitp q mask)
                                  :collect q))
         (probability (%outcome-probability wavefunction outcome measured-qubits)))
    (%project-wavefunction wavefunction outcome mask (if (plusp probability)
                                                         (/ (sqrt probability))
                                                         (flonum 1)))
    state))

(defun %outcome-probability (wavefunction outcome qubits)
  "The probability of measuring the qubits in the ascending list QUBITS of WAVEFUNCTION and obtaining the values of the corresponding bits of the basis state OUTCOME, whose other bits are zero."
  (declare #.*optimize-dangerously-fast*
           (type quantum-state wavefunction)
           (type amplitude-address outcome)
           (type list qubits))
  ;; Sum over the basis states with those values, by injecting the
  ;; values of the measured qubits into every combination of the
  ;; other qubits.
  (psum-dotimes (i (ash (length wavefunction) (- (length qubits))))
    (let ((address i))
      (declare (type amplitude-address address))
      (dolist (q qubits)
        (setf address (inject-bit address q)))
      (probability (aref wavefunction (logior address outcome))))))

(defun %project-wavefunction (wavefunction outcome mask scale)
  "Multiply the amplitudes of WAVEFUNCTION whose basis states agree with OUTCOME on the bits of MASK by SCALE, and set the others to zero."
  (declare #.*optimize-dangerously-fast*
           (type quantum-state wavefunction)
           (type amplitude-address outcome mask)
           (type flonum scale))
  (pdotimes (i (length wavefunction) wavefunction)
    (declare (type amplitude-address i))
    (setf (aref wavefunction i)
          (if (= outcome (logand i mask))
              (* scale (aref wavefunction i))
              (cflonum 0)))))

(defmethod force-measurements (outcome mask (state density-matrix-state))
  ;; A density matrix is collapsed by zeroing every entry whose row or
  ;; column disagrees with the outcome. Entry k of the vectorized
  ;; density matrix is in row k / 2^n and column k mod 2^n.
  (let* ((n (num-qubits state))
         (dim (expt 2 n))
         (rho (state-elements state))
         (outcome (logand outcome mask))
         (probability (loop :for r :below dim
                            :when (= outcome (logand r mask))
                              :sum (realpart (aref rho (+ (* r dim) r))) :of-type flonum)))
    (declare (type quantum-state rho)
             (type amplitude-address outcome mask))
    (let ((scale (if (plusp probability) (/ probability) (flonum 1))))
      (declare (type flonum scale))
      (pdotimes (k (length rho) state)
        (setf (aref rho k)
              (if (and (= outcome (logand k mask))
                       (= outcome (logand (ash k (- n)) mask)))
                  (* scale (aref rho k))
                  (cflonum 0)))))))


(defgeneric get-excited-state-probability (state qubit)
  (:documentation "Get the excited state probability from the wavefunction (if PURE-STATE) or density matrix (if DENSITY-MATRIX-STATE).")
  
  (:method ((state pure-state) qubit)
    (wavefunction-excited-state-probability (state-elements state) qubit))
  
  (:method ((state density-matrix-state) qubit)
    (check-type state density-matrix-state)
    (let ((rho (matrix-view state)))
      (declare (type density-operator-matrix-view rho))
      ;; This is a sum along the diagonal of the DIM x DIM density matrix
      ;; Only indices with qubit in excited state contribute
      (psum-dotimes (k (expt 2 (1- (num-qubits state))))
        (let ((i (index-to-address k qubit 1)))
          (realpart (aref rho i i)))))))

(defmethod measure ((qvm base-qvm) q)
  (check-type q nat-tuple-element)
  (assert (< q (number-of-qubits qvm)) (qvm q)
          "Trying to measure qubit ~D on a QVM with only ~D qubit~:P."
          q
          (number-of-qubits qvm))
  (let* ((excited-probability (get-excited-state-probability (state qvm) q))
         ;; If we had access to truly uniform random variables, the
         ;; standard "inverse transform sampling" would be enough
         ;; here. But due to finite precision we force an extra
         ;; consideration: measurements with probability zero or one
         ;; should be deterministic.
         (cbit (cond ((zerop excited-probability) 0)
                     ((<= (random 1d0) excited-probability) 1)
                     (t 0))))
    ;; Force the non-deterministic measurement.
    (force-measurement cbit q (state qvm) excited-probability)
    ;; Return the qvm.
    (values qvm cbit)))

(defmethod apply-measure-discard-to-state (qvm (state pure-state) (instr quil:measure-discard))
  ;; Simply measure the qubit in INSTR on the QVM.
  (measure qvm (quil:qubit-index (quil:measurement-qubit instr))))

(defmethod apply-measure-discard-to-state (qvm (state density-matrix-state) (instr quil:measure-discard))
  (let* ((rho (state-elements state))
         (n (num-qubits state))
         (q (quil:qubit-index (quil:measurement-qubit instr))))
    (declare (type quantum-state rho))
    (when (< q n)
      (let* ((stride (ash 1 q))
             (pairs (floor (length rho) (* 2 stride)))
             (excess (- (* 2 n) *qubits-required-for-parallelization*))
             (parallel (not (minusp excess))))
        ;; Start with two ranges at the parallel threshold rather than
        ;; waking the entire pool for a small, bandwidth-bound operation.
        (with-parallel-subdivisions (start end pairs :force-parallel parallel
                                     :num-divisions (and parallel
                                                         (min pairs (lparallel:kernel-worker-count)
                                                              (ash 2 excess))))
          (declare #.*optimize-dangerously-fast* (type amplitude-address stride)
                   (type nat-tuple-element n q))
          ;; Each pair of STRIDE-length runs has column bit Q clear, then
          ;; set. Bit N-1 of the pair index is the corresponding row bit:
          ;; erase just the run for which the two outcomes disagree.
          (loop :for pair :from start :below end
                :for base :of-type amplitude-address := (ash pair (1+ q))
                :for offset :of-type amplitude-address := (if (logbitp (1- n) pair) base (+ base stride))
                :do (loop :for i :from offset :below (+ offset stride)
                          :do (setf (aref rho i) (cflonum 0))))))))
  qvm)

(defmethod measure-all ((qvm base-qvm))
  (measure-all-state (state qvm) qvm))

(defgeneric measure-all-state (state qvm)
  (:documentation "The protocol for MEASURE-ALL differs by the STATE type of the QVM."))

(defun collapse-to-basis-state (wavefunction basis-state)
  "Set WAVEFUNCTION to the basis state BASIS-STATE, as measuring all of its qubits with that result does (up to a phase)."
  ;; Reset to |0>
  (bring-to-zero-state wavefunction)
  ;; Rotate the amplitude to BASIS-STATE.
  (rotatef (aref wavefunction 0)
           (aref wavefunction basis-state))
  wavefunction)

(defmethod measure-all-state ((state pure-state) (qvm base-qvm))
  (flet ((index-to-bits (n)
           (loop :for i :below (number-of-qubits qvm)
                 :collect (ldb (byte 1 i) n))))
    (let* ((wf (amplitudes qvm))
           (basis-state (sample-wavefunction-as-distribution-in-parallel-truly
                         wf
                         (flonum (random 1.0d0)))))
      (collapse-to-basis-state wf basis-state)
      ;; Return.
      (values qvm (index-to-bits basis-state)))))

(defmethod measure-all-state ((state density-matrix-state) (qvm base-qvm))
  (multiple-value-bind (qvm-ret measured-bits)
      (naive-measure-all qvm)
    (values
     qvm-ret
     measured-bits)))

;;; This is what the QAM does.
(defun naive-measure-all (qam)
  (let ((measured-bits nil))
    (loop :for q :from (1- (number-of-qubits qam)) :downto 0
          :do (multiple-value-bind (ret-qam bit)
                  (measure qam q)
                (push bit measured-bits)
                (setf qam ret-qam)))
    (values
     qam
     measured-bits)))

(declaim (ftype (function (alexandria:non-negative-fixnum alexandria:non-negative-fixnum) alexandria:non-negative-fixnum) midpoint)
         (inline midpoint))
(defun midpoint (a b)
  "Find the midpoint of two non-negative fixnums A and B where A <= B."
  (declare (type alexandria:non-negative-fixnum a b)
           #.*optimize-dangerously-fast*)
  ;; avoid overflow by not doing (A+B)/2.
  (+ a (floor (the alexandria:non-negative-fixnum (- b a)) 2)))

(defun sample-wavefunction-as-distribution-in-parallel-truly (wf p)
  "Sample the wavefunction as if it was a probability distribution.

Specifically, let C(b) = \sum_{k=0}^{b} |wf[k]|^2. Compute the smallest b' such that C(b') > p. If there is none, which can only happen if rounding left the total probability at or below P, then b' is the last basis state of nonzero probability. Either way, b' has nonzero probability."
  (declare #.*optimize-briskly*
           (type quantum-state wf)
           (type flonum p))
  (assert (and (<= 0 p 1)))
  (let ((min 0)
        (max (length wf))
        (sum< (flonum 0)))
    (declare (type alexandria:non-negative-fixnum min max)
             (type flonum sum<))
    (assert (< min max))
    ;; Starting with the full range of indices we find the correct
    ;; index by iteratively sub dividing the interval [min, max) in
    ;; two, then verifying which half b' is in.
    ;;
    ;; Given a WF of length L, the number of elements squared and
    ;; summed is
    ;;
    ;; L/2 + L/4 + L/8 + ... = L/2 (1-(1/2)^(1+log2(L)))) / (1-1/2) ~= L
    ;;
    ;; TODO: Figure out recursive version that works for multiple
    ;; samples p
    (loop :until (= min (1- max))
          :do
             (assert (plusp (- max min 1)))
             (let* ((mid (midpoint min max))
                    ;; sum values in lower half of interval
                    (sum (+ sum<
                            (psum-dotimes (i (the alexandria:non-negative-fixnum (- mid min)))
                              (let ((i (the alexandria:non-negative-fixnum (+ i min))))
                                (probability (aref wf i)))))))
               (declare (type alexandria:non-negative-fixnum mid)
                        (type flonum sum))
               (cond
                 ;; We didn't find it in the lower half
                 ;; Update the interval to the upper half
                 ((<= sum p)
                  (setf min mid)
                  (setf sum< sum))

                 ;; We found it, update interval to lower half
                 (t
                  (setf max mid)))))
    ;; If rounding left the total probability at or below P, then
    ;; the search ended at the last basis state, whatever its
    ;; probability. Choose the last one with nonzero probability.
    (loop :while (and (plusp min) (zerop (probability (aref wf min))))
          :do (decf min))
    min))


(defun perturb-measured-bits (qvm measured-bits readout-povms)
  "Randomly perturb the values of the bits in MEASURED-BITS in
accordance with any available readout POVMs on the QVM. Returns an
updated list of measured bits."
  ;; This models purely classical bit flips of the measurement record
  ;; which captures the reality of noisy low power dispersive
  ;; measurements of superconducting qubits very well. Here the
  ;; dominant source of error is misclassifying a readout signal due
  ;; to thermal noise that corrupts the signal on its return path out
  ;; of the cryostat.
  (loop :for i :below (number-of-qubits qvm)
        :for c :in measured-bits
        :collect (let ((povm (gethash i readout-povms)))
                   (if povm
                       (destructuring-bind (p00 p01 p10 p11) povm
                         (perturb-measurement c p00 p01 p10 p11))
                       c))))

(declaim (inline sample-cumulative-distribution))
(defun sample-cumulative-distribution (cdf &optional (r (random 1.0d0)))
  "Choose an index of the cumulative distribution function CDF, a nondecreasing vector whose last element is the total probability, with probability proportional to the mass at that index, using the uniform random number R in [0, 1). An index with no mass is never chosen."
  (declare #.*optimize-briskly*
           (type (simple-array flonum (*)) cdf)
           (type flonum r))
  (let* ((last (1- (length cdf)))
         ;; Scale the draw by the total probability, which rounding
         ;; may have moved away from one.
         (p (* (aref cdf last) r))
         (lo 0)
         (hi last))
    (declare (type flonum p)
             (type alexandria:non-negative-fixnum lo hi))
    ;; Find the smallest index whose cumulative probability exceeds P.
    (loop :until (= lo hi)
          :do (let ((mid (midpoint lo hi)))
                (if (< p (aref cdf mid))
                    (setf hi mid)
                    (setf lo (1+ mid)))))
    ;; Only rounding can make P reach the total probability, in which
    ;; case choose the last index with mass.
    (loop :while (and (plusp lo) (= (aref cdf lo) (aref cdf (1- lo))))
          :do (decf lo))
    lo))

(defun sample-wavefunction-multiple-times (wf num-samples)
  "Produce NUM-SAMPLES bitstring samples of the wavefunction WF according to its interpretation as a probability distribution."
  (declare #.*optimize-briskly*
           (type quantum-state wf)
           (type alexandria:non-negative-fixnum num-samples))
  (let ((cdf (cumulative-distribution-function wf))
        (samples (make-array num-samples :element-type 'amplitude-address
                                         :initial-element 0)))
    (dotimes (trial num-samples samples)
      (setf (aref samples trial) (sample-cumulative-distribution cdf)))))

(defun random-uniforms (n)
  "Return a vector of N random numbers drawn uniformly from [0, 1)."
  (let ((uniforms (make-array n :element-type 'flonum)))
    (dotimes (k n uniforms)
      (setf (aref uniforms k) (random (flonum 1))))))

(defun sort-uniforms (uniforms)
  "Return a vector of the positions of the elements of the vector UNIFORMS, which are numbers in [0, 1), in increasing order of the elements. The expected time taken is linear if the elements are uniformly distributed."
  (declare #.*optimize-briskly*
           (type (simple-array flonum (*)) uniforms))
  (let* ((n (length uniforms))
         (starts (make-array (1+ n) :element-type 'alexandria:non-negative-fixnum
                                    :initial-element 0))
         (order (make-array n :element-type 'alexandria:non-negative-fixnum
                              :initial-element 0)))
    (flet ((bucket (k)
             ;; The elements are in [0, 1), so this is below N.
             (min (1- n) (truncate (* n (the (real 0 1) (aref uniforms k)))))))
      ;; Sort the positions into N buckets of equal width, which hold
      ;; one element each on average.
      (dotimes (k n)
        (incf (aref starts (1+ (bucket k)))))
      (loop :for b :from 1 :to n
            :do (incf (aref starts b) (aref starts (1- b))))
      (dotimes (k n)
        (let ((b (bucket k)))
          (setf (aref order (aref starts b)) k)
          (incf (aref starts b))))
      ;; Sort the positions within each bucket.
      (loop :for i :from 1 :below n
            :for k := (aref order i)
            :do (let ((j i))
                  (declare (type alexandria:non-negative-fixnum j))
                  (loop :while (and (plusp j)
                                    (< (aref uniforms k) (aref uniforms (aref order (1- j)))))
                        :do (setf (aref order j) (aref order (1- j)))
                            (decf j))
                  (setf (aref order j) k))))
    order))

(defmacro %sample-basis-states ((index count) probability uniforms)
  "Sample basis states as SAMPLE-BASIS-STATES does, from the COUNT basis states whose probabilities the form PROBABILITY computes, with INDEX bound to a basis state."
  (alexandria:with-gensyms (probability-of uniforms-once count-once num-samples samples
                            total sum order next last-likely i new-sum k)
    `(let* ((,uniforms-once ,uniforms)
            (,count-once ,count)
            (,num-samples (length ,uniforms-once))
            (,samples (make-array ,num-samples :element-type 'amplitude-address
                                               :initial-element 0)))
       (declare (type (simple-array flonum (*)) ,uniforms-once)
                (type alexandria:non-negative-fixnum ,count-once ,num-samples))
       (flet ((,probability-of (,index)
                (declare (type amplitude-address ,index))
                ,probability))
         (declare (inline ,probability-of))
         (let* (;; The random numbers are scaled by the total
                ;; probability, as by SAMPLE-CUMULATIVE-DISTRIBUTION. It's
                ;; summed in the same order as the cumulative
                ;; probabilities below.
                (,total (let ((,sum (flonum 0)))
                          (declare (type flonum ,sum))
                          (dotimes (,i ,count-once ,sum)
                            (incf ,sum (,probability-of ,i)))))
                (,order (sort-uniforms ,uniforms-once))
                (,next 0)
                (,sum (flonum 0))
                (,last-likely 0))
           (declare (type flonum ,total ,sum)
                    (type (simple-array alexandria:non-negative-fixnum (*)) ,order)
                    (type alexandria:non-negative-fixnum ,next ,last-likely))
           ;; Each sample is the first basis state whose cumulative
           ;; probability exceeds its scaled random number, so take the
           ;; samples in increasing order of their random numbers while
           ;; accumulating the probabilities.
           (dotimes (,i ,count-once)
             (when (= ,next ,num-samples)
               (return))
             (let ((,new-sum (+ ,sum (,probability-of ,i))))
               (declare (type flonum ,new-sum))
               (when (< ,sum ,new-sum)
                 (setf ,last-likely ,i))
               (setf ,sum ,new-sum))
             (loop :while (and (< ,next ,num-samples)
                               (< (* ,total (aref ,uniforms-once (aref ,order ,next))) ,sum))
                   :do (setf (aref ,samples (aref ,order ,next)) ,i)
                       (incf ,next)))
           ;; Only rounding can make a scaled random number reach the
           ;; total probability, in which case choose the last basis
           ;; state whose probability added to the total.
           (loop :for ,k :from ,next :below ,num-samples
                 :do (setf (aref ,samples (aref ,order ,k)) ,last-likely))
           ,samples)))))

(defgeneric sample-basis-states (state uniforms)
  (:documentation "For each random number in the vector UNIFORMS, which are drawn uniformly from [0, 1), sample a basis state of STATE from the distribution of the results of measuring all of its qubits. Return a vector of the samples, in the same order.

The samples are those that SAMPLE-CUMULATIVE-DISTRIBUTION chooses with the same random numbers from the CUMULATIVE-DISTRIBUTION-FUNCTION of the probabilities, but the distribution isn't stored: the probabilities are summed once to scale the random numbers, and once more to choose the samples, in increasing order of their random numbers. The time taken is linear in the number of basis states and of samples (expected, for random numbers drawn uniformly), and the space taken is linear in the number of samples.")
  (:method ((state pure-state) uniforms)
    (check-type uniforms (simple-array flonum (*)))
    (let ((wavefunction (state-elements state)))
      (declare (type quantum-state wavefunction))
      (locally (declare #.*optimize-dangerously-fast*)
        (%sample-basis-states (i (length wavefunction))
            (probability (aref wavefunction i))
          uniforms))))
  (:method ((state density-matrix-state) uniforms)
    (check-type uniforms (simple-array flonum (*)))
    (let* ((rho (state-elements state))
           (dim (expt 2 (num-qubits state))))
      (declare (type quantum-state rho)
               (type alexandria:non-negative-fixnum dim))
      (locally (declare #.*optimize-dangerously-fast*)
        ;; The probabilities are the diagonal entries of the density
        ;; matrix, which rounding may make slightly negative.
        (%sample-basis-states (i dim)
            (max (flonum 0) (realpart (aref rho (* i (1+ dim)))))
          uniforms)))))

(defun map-sampled-basis-states (function state num-samples)
  "Call FUNCTION on each of NUM-SAMPLES basis states of STATE in turn, which are sampled independently from the distribution of the results of measuring all of the qubits of STATE, as by SAMPLE-BASIS-STATES with random numbers drawn in order.

The samples are taken in batches of at most the larger of 2^16 and a quarter of the number of basis states. That way, the space taken is linear in NUM-SAMPLES, and for a large state no more than a cumulative distribution would take, while the time taken is linear in NUM-SAMPLES and the number of basis states."
  (let ((batch-size (max (expt 2 16) (floor (expt 2 (num-qubits state)) 4))))
    (loop :for start :from 0 :below num-samples :by batch-size
          :do (map nil function
                   (sample-basis-states state (random-uniforms (min batch-size
                                                                    (- num-samples start))))))))
