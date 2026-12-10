;;;; tests/suite.lisp
;;;;
;;;; Author: Juan M. Bello-Rivas
;;;;         Robert Smith

(in-package #:dqvm2-tests)

(defun run-dqvm2-tests (&key headless)
  "Run the suite on all MPI ranks. If HEADLESS, quit with the collective status."
  ;; Bug in Fiasco commit fe89c0e924c22c667cc11c6fc6e79419fc7c1a8b
  (setf fiasco::*test-run-standard-output* (make-broadcast-stream
                                            *standard-output*))
  (let ((start-mpi (not (mpi:mpi-initialized)))
        (dqvm2::*log-level* ':warning))
    (when start-mpi
      (mpi:mpi-init :thread-support ':mpi-thread-funneled))
    (let ((success
            (unwind-protect
                 (progn
                   (dqvm2::setup-logger)
                   (qvm:prepare-for-parallelization 1)
                   (static-vectors:with-static-vectors ((local 1 :element-type '(signed-byte 32))
                                                        (total 1 :element-type '(signed-byte 32)))
                     (setf (aref local 0)
                           (qvm:boolean-bit (run-package-tests :package ':dqvm2-tests
                                                               :verbose t :interactive nil
                                                               :describe-failures t)))
                     (mpi:mpi-allreduce local total mpi:+mpi-min+)
                     (plusp (aref total 0))))
              (when start-mpi (mpi:mpi-finalize)))))
      (when headless (uiop:quit (qvm:boolean-bit (not success))))
      success)))
