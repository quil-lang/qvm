;;;; tests/program-tests.lisp
;;;;
;;;; Author: Juan M. Bello-Rivas

(in-package #:dqvm2-tests)

(defun make-zero-ket-wavefunction (number-of-amplitudes)
  "Create zero-ket wavefunction."
  (make-array number-of-amplitudes
              :element-type 'qvm:cflonum
              :initial-contents (loop :for i :from 0 :below number-of-amplitudes
                                      :collect (qvm:cflonum (qvm:boolean-bit (zerop i))))))

(defun make-debug-wavefunction (number-of-amplitudes)
  "Give each address a distinguishable complex amplitude for gate comparisons."
  (make-array number-of-amplitudes
              :element-type 'qvm:cflonum
              :initial-contents (loop :for i :from 0 :below number-of-amplitudes
                                      :collect (qvm:cflonum (complex i (- 1 i))))))

(defun run-qvm (number-of-qubits parsed-program &optional initial-wavefunction)
  "Run PARSED-PROGRAM on a PURE-STATE-QVM with qubit size NUMBER-OF-QUBITS and return the wavefunction."
  (let* ((qvm:*compile-before-running* nil)
         (number-of-amplitudes (expt 2 number-of-qubits))
         (state (make-instance 'qvm:pure-state :num-qubits number-of-qubits
                                               :amplitudes (or (and initial-wavefunction (copy-seq initial-wavefunction))
                                                               (make-debug-wavefunction number-of-amplitudes))))
         (qvm (make-instance 'qvm:pure-state-qvm
                             :number-of-qubits number-of-qubits
                             :state state)))
    (qvm:load-program qvm parsed-program :supersede-memory-subsystem t)
    (qvm:run qvm)
    (qvm::amplitudes qvm)))

(defun run-dqvm (number-of-qubits parsed-program &optional initial-wavefunction)
  "Run PARSED-PROGRAM on the real communicator and return this rank's machine."
  (let* ((block-size (ash 1 (max 1 (dqvm2::get-maximum-arity (quil:parsed-program-executable-code parsed-program)))))
         (qvm (make-distributed-qvm :number-of-qubits number-of-qubits
                                    :block-size block-size)))
    (when initial-wavefunction
      (dotimes (i (length (amplitudes qvm)))
        (setf (aref (amplitudes qvm) i)
              (aref initial-wavefunction (get-address-by-offset (addresses qvm) i)))))
    (qvm:load-program qvm parsed-program :supersede-memory-subsystem t)
    (qvm:run qvm)))

(defun local-state-matches-p (qvm expected)
  (loop for value across (amplitudes qvm) for i from 0
        always (quil:double= value (aref expected (get-address-by-offset (addresses qvm) i)))))

(deftest test-deterministic-programs ()
  (let ((number-of-qubits 4)
        (programs '("I 0"
                    "X 1"
                    "Y 2"
                    "Z 3"
                    "I 3; X 2; Y 1; Z 0"
                    "SWAP 0 1"
                    "SWAP 0 2"
                    "CNOT 0 1"
                    "CNOT 1 0"
                    "CNOT 0 2"
                    "CNOT 2 0"
                    "CNOT 1 2"
                    "CNOT 2 1"
                    "CNOT 0 3"
                    "CNOT 3 0"
                    "CNOT 1 3"
                    "CNOT 3 1"
                    "CNOT 2 3"
                    "CNOT 3 2"
                    "RESET; X 1; X 3; RESET 1"
                    "DECLARE theta REAL; MOVE theta[0] 0.7; RX(theta[0]) 2"
                    "CCNOT 0 1 2"
                    "CCNOT 0 2 1"
                    "CCNOT 1 0 2"
                    "CCNOT 2 0 1"
                    "CCNOT 1 2 0"
                    "CCNOT 2 1 0"
                    "I 0; S 1"
                    "S 0; T 1"
                    "I 0; T 1"
                    "T 0; I 1"
                    "CZ 0 1"
                    "CZ 1 0"
                    "CZ 0 2"
                    "CZ 2 0"
                    "CZ 1 2"
                    "CZ 2 1"
                    "ISWAP 0 1"
                    "ISWAP 1 0"
                    "ISWAP 0 2"
                    "ISWAP 2 0"
                    "ISWAP 1 2"
                    "ISWAP 2 1"
                    "CCNOT 0 1 2; X 1; CCNOT 0 2 1; Y 2; CCNOT 1 0 2; H 0; CCNOT 2 0 1; Z 1; CCNOT 1 2 0; H 2; CCNOT 2 1 0")))

    (dolist (program programs)
      (let* ((initial (make-debug-wavefunction (ash 1 number-of-qubits)))
             (expected (run-qvm number-of-qubits (quil:parse-quil program) initial))
             (machine (run-dqvm number-of-qubits (quil:parse-quil program) initial)))
        (is (local-state-matches-p machine expected))))))

(deftest test-measurement-and-classical-control ()
  (let* ((machine (run-dqvm 4 (quil:parse-quil
                               "DECLARE ro BIT[2]; H 3; CNOT 3 0; MEASURE 3 ro[0];
JUMP-UNLESS @done ro[0]; X 1; LABEL @done; MEASURE 1 ro[1]")))
         (bit (dqvm2::bcast (qvm:memory-ref machine "ro" 0)))
         (expected (make-zero-ket-wavefunction 16)))
    (is (= bit (qvm:memory-ref machine "ro" 0) (qvm:memory-ref machine "ro" 1)))
    (when (= bit 1)
      (rotatef (aref expected 0) (aref expected 11)))
    (is (local-state-matches-p machine expected))
    (reset-wavefunction machine 15)
    (fill expected (qvm:cflonum 0))
    (setf (aref expected 15) (qvm:cflonum 1))
    (is (local-state-matches-p machine expected))))

(deftest test-distributed-probability ()
  (let ((machine (run-dqvm 4 (quil:parse-quil "H 0; H 1; H 2; H 3; MEASURE 0"))))
    (is (quil:double= 0.5d0 (dqvm2::wavefunction-excited-state-probability
                             (addresses machine) (amplitudes machine) 1)))))

(deftest test-large-program-counter ()
  (let ((machine (make-distributed-qvm :number-of-qubits 4 :block-size 2))
        (expected (make-zero-ket-wavefunction 16)))
    (setf (qvm::pc machine) (ash 1 32))
    (qvm:transition machine (quil:build-gate "X" nil 3))
    (rotatef (aref expected 0) (aref expected 8))
    (is (local-state-matches-p machine expected))))

(deftest test-chunked-redistribution ()
  (let* ((dqvm2::*max-peers-per-round* 1)
         (machine (make-distributed-qvm :number-of-qubits 6 :block-size 4 :blocks-per-chunk 1))
         (initial (make-debug-wavefunction 64)))
    (dotimes (i (length (amplitudes machine)))
      (setf (aref (amplitudes machine) i) (aref initial (get-address-by-offset (addresses machine) i))))
    (flet ((run (code)
             (qvm:load-program machine (quil:parse-quil code))
             (qvm:run machine)))
      (run "Y 1; X 0")
      (is (null (dqvm2::workspace machine)))
      (run "H 5")
      (let ((workspace (dqvm2::workspace machine)))
        (when (and (> (number-of-processes machine) 1) (plusp (length (amplitudes machine))))
          (is (= 4 (length (dqvm2::exchange-workspace-offsets workspace)))))
        (run "CNOT 0 3; SWAP 4 2; Y 5")
        (is (eq workspace (dqvm2::workspace machine))))
      (is (local-state-matches-p
           machine (run-qvm 6 (quil:parse-quil "Y 1; X 0; H 5; CNOT 0 3; SWAP 4 2; Y 5") initial))))))

(deftest test-wavefunction-checkpoint ()
  (let* ((program "Y 2; CNOT 1 3; H 2")
         (initial (make-debug-wavefunction 16))
         (expected (run-qvm 4 (quil:parse-quil program) initial))
         (machine (run-dqvm 4 (quil:parse-quil program) initial))
         (restored (run-dqvm 4 (quil:parse-quil "I 1")))
         (name (format nil "dqvm-checkpoint-~D.dat" (dqvm2::bcast (random (ash 1 60) (make-random-state t))))))
    (unwind-protect
         (progn
           (when (zerop (mpi:mpi-comm-rank))
             (with-open-file (s name :direction :output :element-type '(unsigned-byte 8)
                                     :if-exists :error)
               (dotimes (i 512) (write-byte 0 s))))
           (mpi:mpi-barrier)
           (save-wavefunction machine name)
           (is (local-state-matches-p machine expected))
           (when (zerop (mpi:mpi-comm-rank))
             (with-open-file (s name :element-type '(unsigned-byte 8))
               (is (= (file-length s) (* 16 qvm::+octets-per-cflonum+)))
               (static-vectors:with-static-vector (pair 1 :element-type 'qvm:cflonum)
                 (is (loop with ptr = (static-vectors:static-vector-pointer pair)
                           for value across expected
                           do (dotimes (i qvm::+octets-per-cflonum+)
                                (setf (cffi:mem-aref ptr :uint8 i) (read-byte s)))
                           always (quil:double= (aref pair 0) value))))))
           (load-wavefunction restored name)
           (is (local-state-matches-p restored expected))
           (qvm:load-program restored (quil:parse-quil "Y 3"))
           (qvm:run restored)
           (is (local-state-matches-p restored (run-qvm 4 (quil:parse-quil "Y 3") expected)))
           ;; Only rank zero expects the wrong size. Nobody may start a read.
           (let ((n (if (zerop (mpi:mpi-comm-rank)) 3 4)))
             (signals error (load-wavefunction (make-distributed-qvm :number-of-qubits n) name)))
           (load-wavefunction restored name)
           (is (local-state-matches-p restored expected)))
      (mpi:mpi-barrier)
      (when (zerop (mpi:mpi-comm-rank)) (uiop:delete-file-if-exists name)))))
