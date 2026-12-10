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