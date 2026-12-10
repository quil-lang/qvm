;;;; src/entry-point.lisp
;;;;
;;;; Author: Juan M. Bello-Rivas

(in-package #:dqvm2)

(defun run-file (filename)
  (let* ((program (quil:read-quil-file filename))
         (code (quil:parsed-program-executable-code program))
         (qvm (make-distributed-qvm :number-of-qubits (quil:qubits-needed program)
                                    :block-size (ash 1 (max 1 (get-maximum-arity code))))))
    (qvm:load-program qvm program :supersede-memory-subsystem t)
    (qvm:prepare-for-parallelization 1)
    (qvm:with-random-state ((qvm:seeded-random-state (get-random-seed)))
      (qvm:run qvm))
    (save-wavefunction qvm "wavefunction.dat")))

(defun entry-point ()
  (let ((args (uiop:command-line-arguments)))
    (unless (= 1 (length args))
      (format *error-output* "Usage: dqvm QUIL-FILE~%")
      (uiop:quit 2))
    (mpi-init :thread-support ':mpi-thread-funneled)
    (handler-bind ((serious-condition #'abort-mpi-job))
      (setup-logger "Welcome to the Rigetti Distributed Quantum Virtual Machine")
      (with-profiling-maybe ("DQVM2" "QVM" "CL-QUIL.FRONTEND" "MPI" "CFFI")
        (run-file (first args)))
      (mpi-finalize))
    (uiop:quit 0)))
