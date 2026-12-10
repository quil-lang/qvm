(in-package :qvm-app-tests)

(defmacro mute (&body body)
  `(let ((*standard-output* (make-broadcast-stream))
         (*trace-output* (make-broadcast-stream)))
     ,@body))

(defun run-qvm-app-tests (&key (verbose nil) (headless nil))
  "Run all qvm-app tests. If VERBOSE is T, print out lots of test info. If HEADLESS is T, disable interactive debugging and quit on completion."
  (setf fiasco::*test-run-standard-output* (make-broadcast-stream *standard-output*))
  (qvm:prepare-for-parallelization)
  (cond
    ((null headless)
     (run-package-tests :package ':qvm-app-tests
                        :verbose verbose
                        :describe-failures t
                        :interactive t))
    (t
     (let ((successp (run-package-tests :package ':qvm-app-tests
                                        :verbose t
                                        :describe-failures t
                                        :interactive nil)))
       (uiop:quit (if successp 0 1))))))


(deftest test-remapping ()
  (let* ((quil (cl-quil:parse-quil "X 1
PRAGMA ADD-KRAUS X 1 \"(1.0 0.0 0.0 1.0)\"
PRAGMA READOUT-POVM 1 \"(0.9 0.2 0.1 0.8)\"
DECLARE ro BIT[1]
MEASURE 1 ro[1]"))
         (processed-quil (qvm-app::process-quil quil))
         (code (cl-quil:parsed-program-executable-code processed-quil))
         (gate-app (aref code 0))
         (add-kraus (aref code 1))
         (readout-povm (aref code 2))
         (measure (aref code 3)))
    ;; test gate application remapped
    (is (zerop
         (cl-quil:qubit-index
          (first (cl-quil:application-arguments gate-app)))))
    ;; test kraus pragma remapped
    (is (zerop
         (first (cl-quil:pragma-qubit-arguments add-kraus))))
    ;; test readout noise pragma remapped
    (is (zerop
         (cl-quil:pragma-qubit-index readout-povm)))
    ;; test types of povm probabilities
    (is (typep (first (cl-quil:pragma-matrix-entries readout-povm))
               'double-float))
    ;; test measurement qubit remapped
    (is (zerop
         (cl-quil:qubit-index
          (cl-quil:measurement-qubit measure))))))

(deftest test-multishot-measure-remapping ()
  (dolist (simulation-method '(qvm-app::pure-state qvm-app::full-density-matrix))
    (let* ((qubits '(1 2 3))
           (quil-code "X 1
X 3
I 2")
           (quil (cl-quil:parse-quil quil-code)))
      ;; process-quil modifies the program so we need to re-parse the source.
      (multiple-value-bind (processed-quil relabeling)
          (mute (qvm-app::process-quil (cl-quil:parse-quil quil-code)))
        (let ((results-1
                (mute
                  (qvm-app::perform-multishot-measure simulation-method quil 4 qubits 1 nil)))
              (results-2
                (mute
                  (qvm-app::perform-multishot-measure simulation-method processed-quil 3 qubits 1 relabeling))))
          (is (equalp results-1 results-2)))))))

(deftest test-multishot-measure-qubits-out-of-bounds ()
  "Test that we handle out-of-bounds measurements correctly, even with relabelings."
  ;; Version #1
  (multiple-value-bind (p relabeling) (qvm-app::process-quil
                                       (quil:safely-parse-quil "X 0"))
    ;; Case 1.A. We have a relabeling, and the thing appropriately
    ;; handles it.
    (let ((answer (mute
                    (qvm-app::perform-multishot-measure 'qvm-app::pure-state p 1 '(0 1) 10 relabeling))))
      (is (every (lambda (result) (and (= 2 (length result))
                                       (= 1 (first result))
                                       (= 0 (second result))))
                 answer)))
    ;; Case 1.B. We don't provide a relabeling.
    (signals error
      (mute
        (qvm-app::perform-multishot-measure 'qvm-app::pure-state p 1 '(0 1) 10 nil))))
  ;; Version #2
  (let* ((p (quil:safely-parse-quil "X 0"))
         (q (qvm:make-qvm (quil::qubits-needed p))))
    (qvm:load-program q p)
    (qvm:run q)
    (signals error (qvm-app::parallel-measure q '(0 1)))))

(deftest test-multishot-measure-disjoint-measurement-qubits ()
  (dolist (simulation-method '(qvm-app::pure-state  qvm-app::full-density-matrix))
    (let ((quil (quil:safely-parse-quil "X 0")))
      (let ((answer (mute
                      ;; measure qubits 1 and 2 which have not been
                      ;; affected by program
                      (qvm-app::perform-multishot-measure simulation-method quil 3 '(1 2) 10 nil))))
        (is (every (lambda (result) (and (= 2 (length result))
                                         (= 0 (first result))
                                         (= 0 (second result))))
                   answer))))))


(deftest test-multishot-simulation-methods ()
  (dolist (simulation-method '(qvm-app::pure-state qvm-app::full-density-matrix))
    (let ((quil (quil:safely-parse-quil
                 "DECLARE ro BIT[1]
X 0
MEASURE 0 ro[0]"))
          (addresses
            (alexandria:plist-hash-table
             (list "ro" (list 0))
             :test 'equal)))
      (let ((answer (mute
                      ;; run 5 times, with no noise
                      (qvm-app::perform-multishot simulation-method quil 2 addresses 5)))
            (expected `((1) (1) (1) (1) (1))))
        (is (equalp (gethash "ro" answer) expected))))))

(defun frequency (predicate list)
  "The fraction of the elements of LIST that satisfy PREDICATE."
  (/ (count-if predicate list) (length list)))

(deftest test-multishot-sampling-stores-results ()
  "The results of terminal measurements, which are sampled from one run of a program, are stored as running the program stores them."
  (let ((quil (quil:safely-parse-quil "DECLARE ro BIT[4]
DECLARE alias BIT[2] SHARING ro OFFSET 2 BIT
DECLARE int INTEGER[2]
DECLARE theta REAL
MOVE theta 0.5
MOVE int[0] 7
X 0
RZ(theta) 1
X 3
MEASURE 0 ro[2]
MEASURE 1 alias[0]
MEASURE 3 alias[1]
MEASURE 1 ro[3]
MEASURE 3 int[1]
MEASURE 0 ro[0]
MEASURE 2
HALT"))
        (addresses (alexandria:plist-hash-table (list "ro" t "int" t "theta" '(0)) :test 'equal)))
    (is (qvm-app::multishot-sampling-start 'qvm-app::pure-state
                                           (let ((qvm (qvm:make-qvm 4)))
                                             (qvm:load-program qvm quil)
                                             qvm)
                                           nil nil))
    ;; The density-matrix method runs every trial.
    (dolist (simulation-method '(qvm-app::pure-state qvm-app::full-density-matrix))
      (let ((answer (mute (qvm-app::perform-multishot simulation-method quil 4 addresses 3))))
        (is (equalp '((1 0 0 0) (1 0 0 0) (1 0 0 0)) (gethash "ro" answer)))
        (is (equalp '((7 1) (7 1) (7 1)) (gethash "int" answer)))
        (is (equalp '((0.5d0) (0.5d0) (0.5d0)) (gethash "theta" answer)))))))

(deftest test-multishot-sampling-statistics ()
  "The results of terminal measurements are distributed as the results of running a program."
  (let ((quil (quil:safely-parse-quil "DECLARE ro BIT[3]
DECLARE theta REAL
MOVE theta 1.2
RY(theta) 0
CNOT 0 2
X 1
MEASURE 2 ro[0]
MEASURE 1 ro[1]
MEASURE 0 ro[2]"))
        (addresses (alexandria:plist-hash-table (list "ro" t) :test 'equal)))
    (dolist (simulation-method '(qvm-app::pure-state qvm-app::full-density-matrix))
      (let ((results (gethash "ro" (qvm:with-random-state ((qvm:seeded-random-state 1))
                                     (mute (qvm-app::perform-multishot simulation-method quil 3 addresses 5000))))))
        (is (every (lambda (bits) (and (= 1 (second bits)) (= (first bits) (third bits)))) results))
        (is (< (abs (- (expt (sin 0.6d0) 2) (frequency (lambda (bits) (= 1 (first bits))) results)))
               0.03)))))
  ;; Measurements that aren't at the end of a program aren't sampled
  ;; from its final state.
  (let ((results (gethash "ro" (mute (qvm-app::perform-multishot
                                      'qvm-app::pure-state
                                      (quil:safely-parse-quil "DECLARE ro BIT[2]
H 0
MEASURE 0 ro[0]
H 0
MEASURE 0 ro[1]")
                                      1
                                      (alexandria:plist-hash-table (list "ro" t) :test 'equal)
                                      200)))))
    (is (< 0 (frequency (lambda (bits) (/= (first bits) (second bits))) results) 1))))

(deftest test-multishot-sampling-eligibility ()
  "Only programs whose measurements are all at the end, and whose other instructions are deterministic, are run once to sample their trials."
  (flet ((sampling-start (program &key gate-noise)
           (let* ((quil (quil:safely-parse-quil program))
                  (qvm (mute (qvm-app::make-appropriate-qvm 'qvm-app::pure-state quil 2 gate-noise nil))))
             (qvm:load-program qvm quil)
             (qvm-app::multishot-sampling-start 'qvm-app::pure-state qvm gate-noise nil))))
    (is (eql 1 (sampling-start "H 0; MEASURE 0")))
    (is (eql 2 (sampling-start "DECLARE ro BIT; DECLARE theta REAL; MOVE theta 1.0; RX(theta) 0; MEASURE 0 ro; MEASURE 1; HALT")))
    (is (eql 2 (sampling-start "DECLARE ro BIT; NOT ro; RESET; HALT")))
    (is (null (sampling-start "H 0; MEASURE 0; H 0; MEASURE 0")))
    (is (null (sampling-start "DECLARE ro BIT; H 0; MEASURE 0 ro; NOT ro")))
    (is (null (sampling-start "H 0; RESET 0; MEASURE 0")))
    (is (null (sampling-start "DECLARE ro BIT; LABEL @a; H 0; MEASURE 0 ro; JUMP-WHEN @a ro")))
    (is (null (sampling-start "H 0; HALT; MEASURE 0")))
    (is (null (sampling-start "H 0; MEASURE 0" :gate-noise '(0.0 0.0 0.0))))
    (is (null (sampling-start "PRAGMA READOUT-POVM 0 \"(0.9 0.1 0.1 0.9)\"
H 0
MEASURE 0")))))

(deftest test-multishot-measure-statistics ()
  "The measured bits are distributed as the results of measuring the prepared state."
  (let ((quil (quil:safely-parse-quil "RY(1.2) 0; CNOT 0 2; X 1")))
    (dolist (simulation-method '(qvm-app::pure-state qvm-app::full-density-matrix))
      (let ((results (qvm:with-random-state ((qvm:seeded-random-state 1))
                       (mute (qvm-app::perform-multishot-measure simulation-method quil 3 '(2 1 2 0) 5000 nil)))))
        (is (every (lambda (bits)
                     (destructuring-bind (b2 b1 b2* b0) bits
                       (and (= b2 b2* b0) (= 1 b1))))
                   results))
        (is (< (abs (- (expt (sin 0.6d0) 2) (frequency (lambda (bits) (= 1 (first bits))) results)))
               0.03))))))

(deftest test-multishot-measure-prepares-once ()
  "The measured bits of every trial come from the same prepared state, even if preparing it is random."
  (let ((quil (quil:safely-parse-quil "PRAGMA ADD-KRAUS I 0 \"(0.7071067811865476 0.0 0.0 0.7071067811865476)\"
PRAGMA ADD-KRAUS I 0 \"(0.0 0.7071067811865476 0.7071067811865476 0.0)\"
I 0")))
    (dotimes (i 10)
      (let ((results (mute (qvm-app::perform-multishot-measure 'qvm-app::pure-state quil 1 '(0) 20 nil))))
        (is (every (lambda (bits) (equal bits (first results))) results))))))

(defun zero-wavefunction (num-qubits)
  "Return a wavefunction of NUM-QUBITS qubits in the state |0...0>."
  (let ((wavefunction (qvm::make-lisp-cflonum-vector (expt 2 num-qubits))))
    (setf (aref wavefunction 0) (qvm:cflonum 1))
    wavefunction))

(deftest test-multishot-measure-collapses-persistent-state ()
  "Measuring a persistent wavefunction leaves it as the last trial's measurements leave it."
  (let ((persistent-wavefunction qvm-app::**persistent-wavefunction**))
    (unwind-protect
         (progn
           ;; Measuring some qubits collapses them only.
           (setf qvm-app::**persistent-wavefunction** (zero-wavefunction 3))
           (let* ((results (mute (qvm-app::perform-multishot-measure
                                  'qvm-app::pure-state
                                  (quil:safely-parse-quil "H 0; H 1; H 2")
                                  3 '(2 0) 10 nil)))
                  (wavefunction qvm-app::**persistent-wavefunction**)
                  (last (car (last results))))
             (is (quil::double= (first last) (qvm::wavefunction-excited-state-probability wavefunction 2)))
             (is (quil::double= 0.5d0 (qvm::wavefunction-excited-state-probability wavefunction 1)))
             (is (quil::double= (second last) (qvm::wavefunction-excited-state-probability wavefunction 0))))
           ;; Measuring all of them leaves a basis state.
           (setf qvm-app::**persistent-wavefunction** (zero-wavefunction 2))
           (let* ((results (mute (qvm-app::perform-multishot-measure
                                  'qvm-app::pure-state
                                  (quil:safely-parse-quil "H 0; H 1; S 1")
                                  2 '(1 0) 10 nil)))
                  (last (car (last results))))
             (is (= 1 (aref qvm-app::**persistent-wavefunction** (+ (* 2 (first last)) (second last)))))))
      (setf qvm-app::**persistent-wavefunction** persistent-wavefunction))))

(deftest test-multishot-measure-collapses-persistent-state-when-cut-short ()
  "If the trials are cut short, as by the deadline of a request, a persistent wavefunction is left as the last trial that measured it leaves it."
  (let ((persistent-wavefunction qvm-app::**persistent-wavefunction**)
        (perturb-measured-bit #'qvm::perturb-measured-bit)
        (readouts 0))
    (unwind-protect
         (progn
           (setf qvm-app::**persistent-wavefunction** (zero-wavefunction 3))
           ;; Run out of time while reading out the fifth trial.
           (with-mocked-function-definitions
               ((qvm::perturb-measured-bit (lambda (qvm qubit bit)
                                            (when (= 10 (incf readouts))
                                              (error 'qvm:deadline-exceeded))
                                            (funcall perturb-measured-bit qvm qubit bit))))
             (signals qvm:deadline-exceeded
               (mute (qvm-app::perform-multishot-measure 'qvm-app::pure-state
                                                         (quil:safely-parse-quil "H 0; H 1; H 2")
                                                         3 '(0 2) 100 nil))))
           (let ((wavefunction qvm-app::**persistent-wavefunction**))
             (is (member (qvm::wavefunction-excited-state-probability wavefunction 0) '(0 1)
                         :test #'quil::double=))
             (is (quil::double= 0.5d0 (qvm::wavefunction-excited-state-probability wavefunction 1)))
             (is (member (qvm::wavefunction-excited-state-probability wavefunction 2) '(0 1)
                         :test #'quil::double=))))
      (setf qvm-app::**persistent-wavefunction** persistent-wavefunction))))


(deftest test-expectation-hadamard-plus ()
  (dolist (simulation-method '(qvm-app::pure-state qvm-app::full-density-matrix))
    (let ((state-prep (quil:safely-parse-quil "H 0")) ; we are in the |+> state
          (ops (mapcar #'quil:safely-parse-quil
                       (list "X 0"
                             "Y 0"
                             "Z 0"))))
      (let ((answer (mute
                      (qvm-app::perform-expectation simulation-method state-prep ops 1))))
        (is (every #'quil::double=
                   answer
                   '(1.0 0.0 0.0)))))))

(deftest test-expectation-hadamard-minus ()
  (dolist (simulation-method '(qvm-app::pure-state qvm-app::full-density-matrix))
    (let ((state-prep (quil:safely-parse-quil "X 0
H 0")) ; we are in the |-> state
          (ops (mapcar #'quil:safely-parse-quil
                       (list "X 0"
                             "Y 0"
                             "Z 0"))))
      (let ((answer (mute
                      (qvm-app::perform-expectation simulation-method state-prep ops 1))))
        (is (every #'quil::double=
                   answer
                   '(-1.0 0.0 0.0)))))))


(deftest test-expectation-mixed-op ()
  (dolist (simulation-method '(qvm-app::pure-state qvm-app::full-density-matrix))
    (let ((state-prep (quil:safely-parse-quil "H 0"))
          (ops (list (quil:safely-parse-quil "X 0
Y 1"))))
      (let ((answer (mute
                      ;; we run on 5 qubits, just to make sure matrices are forced
                      ;; to a compatible size
                      (qvm-app::perform-expectation simulation-method state-prep ops 5))))
        (is (quil::double= 0.0 (first answer)))))))

(deftest test-expectation-of-y ()
  "Both simulation methods compute the expectation value of Y, whose matrix isn't symmetric, in a Y eigenstate."
  (dolist (simulation-method '(qvm-app::pure-state qvm-app::full-density-matrix))
    (let ((answer (mute (qvm-app::perform-expectation
                         simulation-method
                         ;; Qubit 1 is in the +1 eigenstate of Y.
                         (quil:safely-parse-quil "H 1; S 1; X 0")
                         (mapcar #'quil:safely-parse-quil '("Y 1" "Z 0; Y 1" "Y 0"))
                         2))))
      (is (every #'quil::double= answer '(1.0d0 -1.0d0 0.0d0))))))

(deftest test-expectation-leaves-state-unchanged ()
  "Computing expectation values doesn't change a persistent wavefunction, whose state may be prepared by earlier requests."
  (let ((persistent-wavefunction qvm-app::**persistent-wavefunction**)
        (wavefunction (qvm::make-lisp-cflonum-vector 2)))
    ;; The state |+>.
    (fill wavefunction (qvm:cflonum (sqrt 0.5d0)))
    (unwind-protect
         (progn
           (setf qvm-app::**persistent-wavefunction** wavefunction)
           (dotimes (i 2)
             (is (every #'quil::double=
                        (mute (qvm-app::perform-expectation
                               'qvm-app::pure-state
                               (quil:safely-parse-quil "")
                               (mapcar #'quil:safely-parse-quil '("X 0" "Z 0"))
                               1))
                        '(1.0d0 0.0d0)))
             (is (every (lambda (z) (quil::double= (sqrt 0.5d0) z)) wavefunction))))
      (setf qvm-app::**persistent-wavefunction** persistent-wavefunction))))

(defun operator-matrix (op num-qubits)
  "The matrix of the operator OP, a program, on NUM-QUBITS qubits, whose columns are the results of applying OP to the basis states."
  (let* ((dim (expt 2 num-qubits))
         (matrix (make-array (list dim dim))))
    (dotimes (j dim matrix)
      (let* ((qvm (qvm:make-qvm num-qubits))
             (amplitudes (qvm::amplitudes qvm)))
        (fill amplitudes (qvm:cflonum 0))
        (setf (aref amplitudes j) (qvm:cflonum 1))
        (qvm:load-program qvm op)
        (qvm:run qvm)
        (dotimes (i dim)
          (setf (aref matrix i j) (aref (qvm::amplitudes qvm) i)))))))

(defun linear-algebra-expectation (simulation-method state-prep op num-qubits gate-noise)
  "The expectation value of the operator OP in the state that STATE-PREP prepares, computed from their matrices."
  (let ((qvm (mute (qvm-app::make-appropriate-qvm simulation-method state-prep num-qubits gate-noise nil)))
        (o (operator-matrix op num-qubits))
        (dim (expt 2 num-qubits)))
    (qvm:load-program qvm state-prep)
    (qvm:run qvm)
    (let ((state (qvm::amplitudes qvm)))
      (ecase simulation-method
        ;; <ψ|O|ψ> = Σ_ij conj(ψ_i) O_ij ψ_j
        (qvm-app::pure-state
         (loop :for i :below dim
               :sum (loop :for j :below dim
                          :sum (* (conjugate (aref state i)) (aref o i j) (aref state j)))))
        ;; tr(O ρ) = Σ_ij O_ij ρ_ji
        (qvm-app::full-density-matrix
         (loop :for i :below dim
               :sum (loop :for j :below dim
                          :sum (* (aref o i j) (aref state (+ (* j dim) i))))))))))

(deftest test-expectation-against-linear-algebra ()
  "Expectation values of Pauli and other observables, on asymmetrically placed and entangled qubits, agree with those computed from the matrices of the observables and of the pure or mixed states."
  (let ((num-qubits 4)
        (state-prep (quil:safely-parse-quil
                     "H 0; CNOT 0 2; RY(0.7) 3; CNOT 3 1; S 2; T 1; RX(1.1) 0; CZ 2 3; PHASE(0.4) 3; Y 1"))
        (operators (list "Y 2" "X 0; Y 3" "Y 0; Y 3" "Z 1; Y 0; X 2" "Y 0; Y 1; Y 2; Z 3"
                         "Z 3" "I 1" "" "X 0; X 0" "DAGGER Y 2" "H 1" "CNOT 2 0"
                         "DEFGATE M:
    1, i, 0, 0
    -i, 0, 0, 2
    0, 0, -1, 0.5*i
    0, 2, -0.5*i, 0.3

M 2 0")))
    (loop :for (simulation-method gate-noise threshold) :in '((qvm-app::pure-state nil 1)
                                                              (qvm-app::pure-state nil 30)
                                                              (qvm-app::full-density-matrix nil 30)
                                                              (qvm-app::full-density-matrix (0.1d0 0.05d0 0.02d0) 30))
          :do (let ((qvm::*qubits-required-for-parallelization* threshold))
                (loop :for value :in (mute (handler-bind ((warning #'muffle-warning))
                                             (qvm-app::perform-expectation
                                              simulation-method
                                              state-prep
                                              (mapcar #'quil:safely-parse-quil operators)
                                              num-qubits
                                              :gate-noise gate-noise)))
                      :for op :in operators
                      :for expected := (linear-algebra-expectation simulation-method
                                                                   state-prep
                                                                   (quil:safely-parse-quil op)
                                                                   num-qubits
                                                                   gate-noise)
                      :do (is (< (abs (- value expected)) 1d-10)))))))

(deftest test-expectation-of-pauli-gates-with-parameters ()
  "Applying a Pauli gate with parameters is an error, in observables too."
  (dolist (simulation-method '(qvm-app::pure-state qvm-app::full-density-matrix))
    (signals error
      (mute (qvm-app::perform-expectation simulation-method
                                          (quil:safely-parse-quil "H 0")
                                          (list (quil:safely-parse-quil "X(0.5) 0"))
                                          1)))))

(define-condition server-started-condition ()
  ()
  (:documentation "A throw-away condition for testing server startup behaviour."))

(deftest test-server-startup-behaviour ()
  "Test that providing -p without -S does *not* start the server."
  (with-mocked-function-definitions
      ((qvm-app::quit-nicely (lambda (&optional (code 0))
                               (is (zerop code))
                               (return-from test-server-startup-behaviour)))
       (qvm-app::start-server-app (lambda (host port)
                                    (declare (ignore host port))
                                    (signal 'server-started-condition)))
       ;; The entry point of qvm-app sets an error handler, which
       ;; would catch the condition signalled above; entry point also
       ;; disables the debugger and causes SBCL to exit. We don't want
       ;; that, so we mock that function to do nothing.
       (qvm-app::setup-debugger (constantly nil)))
    (not-signals server-started-condition
      ;; We mock the definition of qvm-app's server startup functions
      ;; and signal a condition if they are invoked. If the test is to
      ;; pass, then those functions should not be invoked and no
      ;; condition should be signalled.
      (with-input-from-string (*standard-input* "H 0")
        (qvm-app::%main (list "qvm-app" "-p" "1000"))
        ;; Note: this should be unreachable because we quit-nicely.
        (is nil)))))

(deftest test-update-available ()
  (multiple-value-bind (update-available-p update)
      (qvm-app::sdk-update-available-p "0.0.0")
    (if update-available-p
        ;; If the network is down, then update-available-p is NIL, but
        ;; we don't want to error in that case. Skip instead.
        (is update)
        (skip))))



(deftest test-pauli-noise-simulation-methods ()
  "Both simulation methods apply gate and measurement Pauli noise."
  (dolist (simulation-method '(qvm-app::pure-state qvm-app::full-density-matrix))
    (let ((probabilities (nth-value 1 (mute (qvm-app::perform-probabilities
                                             simulation-method
                                             (quil:safely-parse-quil "I 0")
                                             1
                                             :gate-noise '(1.0d0 0.0d0 0.0d0))))))
      (is (every #'quil::double= probabilities '(0.0d0 1.0d0))))
    (let ((answer (mute (qvm-app::perform-multishot
                         simulation-method
                         (quil:safely-parse-quil "DECLARE ro BIT; MEASURE 0 ro")
                         1
                         (alexandria:plist-hash-table (list "ro" t) :test 'equal)
                         3
                         :measurement-noise '(1.0d0 0.0d0 0.0d0)))))
      (is (equalp (gethash "ro" answer) '((1) (1) (1)))))))

(deftest test-multishot-measure-readout-noise-independent-of-qubits ()
  "The readout noise of a qubit doesn't depend on which other qubits are measured."
  (dolist (simulation-method '(qvm-app::pure-state qvm-app::full-density-matrix))
    (flet ((measure-qubits (qubits)
             (mute
               (qvm-app::perform-multishot-measure
                simulation-method
                (quil:safely-parse-quil "PRAGMA READOUT-POVM 0 \"(0.0 0.0 1.0 1.0)\"
I 0
I 1")
                2 qubits 2 nil))))
      (is (equalp '((1 0) (1 0)) (measure-qubits '(0 1))))
      (is (equalp '((1) (1)) (measure-qubits '(0))))
      (is (equalp '((1 1 0) (1 1 0)) (measure-qubits '(0 0 1)))))))

(deftest test-expectation-with-gate-noise ()
  "Noise affects the prepared state, but not the observables."
  (dolist (simulation-method '(qvm-app::pure-state qvm-app::full-density-matrix))
    (let ((answer (mute (qvm-app::perform-expectation
                         simulation-method
                         (quil:safely-parse-quil "I 0")
                         (list (quil:safely-parse-quil "Z 0"))
                         1
                         :gate-noise '(1.0d0 0.0d0 0.0d0)))))
      ;; The noise turns the prepared state into |1>.
      (is (quil::double= -1.0d0 (first answer))))))

(deftest test-multishot-resets-classical-memory ()
  "Each multishot trial starts with fresh classical memory."
  (dolist (simulation-method '(qvm-app::pure-state qvm-app::full-density-matrix))
    (let ((answer (mute (qvm-app::perform-multishot
                         simulation-method
                         (quil:safely-parse-quil "DECLARE b BIT; NOT b")
                         0
                         (alexandria:plist-hash-table (list "b" t) :test 'equal)
                         3))))
      (is (equalp (gethash "b" answer) '((1) (1) (1)))))))

(deftest test-request-random-states ()
  "Requests may be seeded with any non-negative integer."
  (flet ((draw (seed)
           (qvm:with-random-state ((qvm-app::get-random-state seed))
             (mt19937:random 1.0d0))))
    (is (= (draw (expt 2 40)) (draw (expt 2 40))))
    (is (/= (draw 0) (draw 1))))
  (signals error (qvm-app::get-random-state -1))
  (signals error (qvm-app::get-random-state 1.5)))

(deftest test-noise-pragmas-are-not-consumed ()
  "Configuring a QVM from a program doesn't change the program."
  (let ((quil (quil:safely-parse-quil "PRAGMA READOUT-POVM 0 \"(0.0 0.0 1.0 1.0)\"
PRAGMA ADD-KRAUS I 0 \"(1.0 0.0 0.0 1.0)\"
I 0")))
    (dotimes (i 2)
      (let ((qvm (mute (qvm-app::make-appropriate-qvm 'qvm-app::pure-state quil 1 nil nil))))
        (is (= 1 (hash-table-count (qvm::readout-povms qvm))))
        (is (= 1 (hash-table-count (qvm::noisy-gate-definitions qvm))))))))

(deftest test-qubit-mapping-preserves-order ()
  "Qubits are renumbered in increasing order, except for a persistent wavefunction."
  (multiple-value-bind (quil mapping)
      (mute (qvm-app::process-quil (quil:safely-parse-quil "X 3; H 1")))
    (is (equalp #(1 3) mapping))
    (is (equal '(1 0)
               (map 'list (lambda (isn) (quil:qubit-index (first (quil:application-arguments isn))))
                    (quil:parsed-program-executable-code quil)))))
  (is (equalp #() (nth-value 1 (mute (qvm-app::process-quil (quil:safely-parse-quil "DECLARE b BIT; NOT b"))))))
  (let ((old qvm-app::**persistent-wavefunction**))
    (unwind-protect
         (progn
           (setf qvm-app::**persistent-wavefunction** (qvm::make-lisp-cflonum-vector 16))
           (multiple-value-bind (quil mapping)
               (qvm-app::process-quil (quil:safely-parse-quil "X 3"))
             (is (null mapping))
             (is (= 3 (quil:qubit-index
                       (first (quil:application-arguments
                               (aref (quil:parsed-program-executable-code quil) 0))))))))
      (setf qvm-app::**persistent-wavefunction** old))))

(defmacro with-test-server ((url &optional (port (gensym "PORT-"))) &body body)
  "Run a QVM server on the loopback interface while executing BODY, with URL bound to the server's URL, and PORT bound to its port."
  `(progn
     ;; Port 0 asks the operating system for a free port.
     (qvm-app::start-server "127.0.0.1" 0)
     (unwind-protect
          (let* ((,port (tbnl:acceptor-port qvm-app::*app*))
                 (,url (format nil "http://127.0.0.1:~D/" ,port)))
            (declare (ignorable ,port))
            ,@body)
       (qvm-app::stop-server))))

(defun post-request (url plist &key additional-headers)
  "POST the JSON object with keys and values PLIST to URL. Return the body of the response as a string, and its status code."
  (post-text url
             (with-output-to-string (s)
               (yason:encode (alexandria:plist-hash-table plist :test 'equal) s))
             :additional-headers additional-headers))

(defun post-text (url text &key additional-headers)
  "POST TEXT, a string or a vector of octets, to URL as JSON. Return the body of the response as a string, and its status code."
  (multiple-value-bind (body status)
      (drakma:http-request url
                           :method :post
                           :content text
                           :content-type "application/json"
                           :additional-headers additional-headers)
    (values (if (stringp body) body (map 'string #'code-char body))
            status)))

(defun raw-request (port &rest lines)
  "Send the LINES of an HTTP request to the server on PORT, followed by an empty line. Return the status line of the response, or NIL if the server closes the connection without responding."
  (let ((socket (usocket:socket-connect "127.0.0.1" port :element-type 'character)))
    (unwind-protect
         (let ((stream (usocket:socket-stream socket)))
           (dolist (line (append lines '("")))
             (format stream "~A~C~C" line #\Return #\Linefeed))
           (finish-output stream)
           (and (usocket:wait-for-input socket :timeout 10 :ready-only t)
                (read-line stream nil nil)))
      (usocket:socket-close socket))))

(deftest test-server-requests ()
  "The server validates requests, limits their resources, and reports their errors."
  (let ((simulation-method qvm-app::*simulation-method*)
        (time-limit qvm-app::*time-limit*)
        (memory-budget qvm-app::*memory-budget*)
        (max-request-octets qvm-app::*max-request-octets*)
        (logger qvm-app::*logger*)
        (log (make-string-output-stream))
        (twenty-qubits (format nil "~{I ~D~^; ~}" (alexandria:iota 20))))
    (unwind-protect
         (progn
           (setf qvm-app::*simulation-method* 'qvm-app::pure-state
                 qvm-app::*logger* (make-instance 'cl-syslog:rfc5424-logger
                                                  :app-name "qvm"
                                                  :facility ':local0
                                                  :maximum-priority ':debug
                                                  :log-writer (cl-syslog:stream-log-writer log)))
           (with-test-server (url port)
             (flet ((request (&rest plist)
                      (post-request url plist)))
               (is (= 200 (nth-value 1 (request "type" "ping"))))
               ;; Invalid requests are described, and their types aren't
               ;; interned.
               (multiple-value-bind (body status) (request "type" "QVM-TEST-UNKNOWN-TYPE")
                 (is (= 400 status))
                 (is (hash-table-p (yason:parse body)))
                 (is (search "Unknown request type" body)))
               (is (null (find-symbol "QVM-TEST-UNKNOWN-TYPE" :keyword)))
               (is (= 400 (nth-value 1 (request "type" "wavefunction" "compiled-quil" "H 0" "rng-seed" -1))))
               (is (= 400 (nth-value 1 (request "type" "wavefunction" "compiled-quil" "H("))))
               (is (= 400 (nth-value 1 (request "type" "multishot-measure" "compiled-quil" "H 0"
                                                "qubits" '(0) "trials" (expt 10 9)))))
               (is (= 400 (nth-value 1 (post-text url (concatenate 'string
                                                                   (make-string 1000 :initial-element #\[)
                                                                   (make-string 1000 :initial-element #\]))))))
               ;; Errors in programs are described.
               (multiple-value-bind (body status) (request "type" "wavefunction" "compiled-quil" "FOO 0")
                 (is (= 500 status))
                 (is (search "FOO" body)))
               ;; A request is stopped at the time limit, even in the
               ;; middle of a program.
               (setf qvm-app::*time-limit* 0.1d0)
               (multiple-value-bind (body status) (request "type" "wavefunction"
                                                           "compiled-quil" "LABEL @loop; JUMP @loop")
                 (is (= 503 status))
                 (is (search "deadline" body)))
               (setf qvm-app::*time-limit* nil)
               (is (= 200 (nth-value 1 (request "type" "ping"))))
               ;; Requests need memory for their states and results.
               (setf qvm-app::*memory-budget* (expt 1024 2))
               (is (= 400 (nth-value 1 (request "type" "wavefunction" "compiled-quil" twenty-qubits))))
               (is (= 400 (nth-value 1 (request "type" "multishot-measure" "compiled-quil" "H 0"
                                                "qubits" '(0) "trials" (expt 10 6)))))
               (setf qvm-app::*memory-budget* (* 64 (expt 1024 2))
                     qvm-app::**memory-reserved** (* 60 (expt 1024 2)))
               (is (= 503 (nth-value 1 (request "type" "wavefunction" "compiled-quil" twenty-qubits))))
               (setf qvm-app::**memory-reserved** 0)
               (is (= 200 (nth-value 1 (request "type" "wavefunction" "compiled-quil" twenty-qubits))))
               (is (zerop qvm-app::**memory-reserved**))
               ;; Request bodies are limited, and they're refused
               ;; before they're read.
               (setf qvm-app::*max-request-octets* 10)
               (is (= 413 (nth-value 1 (request "type" "ping"))))
               (setf qvm-app::*max-request-octets* max-request-octets)
               (is (search " 413 " (raw-request port "POST / HTTP/1.1" "Host: localhost"
                                                "Content-Length: 6000000000")))
               (is (search " 400 " (raw-request port "POST /%zz HTTP/1.1" "Host: localhost"
                                                "Content-Length: 6000000000")))
               (is (search " 404 " (raw-request port "GET /qvm-test HTTP/1.1" "Host: localhost"
                                                "Content-Length: 6000000000")))
               (is (search " 411 " (raw-request port "POST / HTTP/1.1" "Host: localhost")))
               (is (null (raw-request port "POST / HTTP/1.1" "Host: localhost"
                                      "Transfer-Encoding: chunked" "" "2" "{}" "0")))
               (is (= 400 (nth-value 1 (post-text url ""))))
               (is (= 400 (nth-value 1 (post-text url (make-array 2 :element-type '(unsigned-byte 8)
                                                                    :initial-contents '(255 254))))))
               ;; Results are streamed.
               (multiple-value-bind (body status)
                   (request "type" "multishot"
                            "compiled-quil" "DECLARE ro BIT; X 0; MEASURE 0 ro"
                            "addresses" (alexandria:plist-hash-table '("ro" t) :test 'equal)
                            "trials" 3)
                 (is (= 200 status))
                 (is (equalp '((1) (1) (1)) (gethash "ro" (yason:parse body)))))
               ;; API keys aren't logged.
               (is (= 200 (nth-value 1 (post-request url '("type" "ping")
                                                     :additional-headers '(("X-Api-Key" . "QVM-TEST-SECRET-KEY"))))))
               (let ((log (get-output-stream-string log)))
                 (is (search "Got ping request" log))
                 (is (null (search "QVM-TEST-SECRET-KEY" log)))))))
      (setf qvm-app::*simulation-method* simulation-method
            qvm-app::*time-limit* time-limit
            qvm-app::*memory-budget* memory-budget
            qvm-app::**memory-reserved** 0
            qvm-app::*max-request-octets* max-request-octets
            qvm-app::*logger* logger))))

(deftest test-request-foreign-memory ()
  "Foreign memory allocated for a request is recorded, so that it can be freed after the request."
  (let ((qvm-app::*request-finalizers* '()))
    (multiple-value-bind (vector finalizer)
        (qvm:allocate-vector (make-instance 'qvm-app::request-c-allocation :length 4))
      (declare (ignore vector))
      (is (equal (list finalizer) qvm-app::*request-finalizers*))
      ;; Freeing explicitly, and then again (as by the garbage
      ;; collector), is safe.
      (funcall finalizer)
      (funcall finalizer))))

(deftest test-persistent-wavefunction-requests-are-serialized ()
  "The server handles requests that use the persistent wavefunction one at a time."
  (let ((simulation-method qvm-app::*simulation-method*)
        (persistent-wavefunction qvm-app::**persistent-wavefunction**)
        (wavefunction (qvm::make-lisp-cflonum-vector 2)))
    (setf (aref wavefunction 0) #C(1.0d0 0.0d0))
    (unwind-protect
         (progn
           (setf qvm-app::*simulation-method* 'qvm-app::pure-state
                 qvm-app::**persistent-wavefunction** wavefunction)
           (with-test-server (url)
             (let* ((status nil)
                    (thread nil))
               (bt:with-lock-held (qvm-app::**persistent-wavefunction-lock**)
                 (setf thread (bt:make-thread
                               (lambda ()
                                 (setf status (nth-value 1 (post-request url '("type" "run-for-effect"
                                                                               "compiled-quil" "X 0")))))))
                 ;; The request waits for the persistent wavefunction.
                 (sleep 0.5)
                 (is (null status))
                 (is (= 1 (realpart (aref wavefunction 0)))))
               (bt:join-thread thread)
               (is (eql 200 status))
               (is (= 1 (realpart (aref wavefunction 1)))))))
      (setf qvm-app::*simulation-method* simulation-method
            qvm-app::**persistent-wavefunction** persistent-wavefunction))))