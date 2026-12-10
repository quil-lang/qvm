;;;; execution.lisp
;;;;
;;;; Author: Robert Smith

(in-package #:qvm)

;;; Execution of quantum programs on QVM instances.

(defun nop-count (code)
  "Number of NOPs in a vector of instructions CODE."
  (count-if (lambda (x) (typep x 'quil:no-operation)) code))

(defmethod run :before ((qvm pure-state-qvm))
  ;; A program compiled before superoperators were defined would
  ;; silently ignore them.
  (when (and (program-compiled-p qvm)
             (plusp (hash-table-count (superoperator-definitions qvm))))
    (error "The program loaded into ~A was compiled before superoperators ~
            were defined, so it can't apply them. Load the program again."
           qvm))
  ;; Compile the program before running it.
  (when *compile-before-running*
    (when *transition-verbose*
      (format *trace-output* "~&; Compiling program loaded into QVM...~%"))
    (let ((start (get-internal-real-time))
          (old-nop-count (nop-count (program qvm))))
      (compile-loaded-program qvm)
      (when *transition-verbose*
        (format *trace-output* "~&; Compiled in ~D ms.~%"
                (round (* (/ 1000 internal-time-units-per-second)
                          (- (get-internal-real-time) start))))
        (let ((eliminated (- (nop-count (program qvm)) old-nop-count)))
          (format *trace-output* "~&; Optimization eliminated ~D instruction~:P (~5F%).~%"
                  eliminated
                  (float (* 100 (/ eliminated (max 1 (length (program qvm))))))))
        (finish-output *trace-output*)))))

(defmethod run ((qvm classical-memory-mixin))
  ;; Actually start the execution.
  (setf (pc qvm) 0)
  (loop :until (or (null (pc qvm)) (>= (pc qvm) (loaded-program-length qvm))) :do
          (setf qvm
		(transition qvm (current-instruction qvm)))
        :finally (return qvm)))

(defmethod run :after ((qvm base-qvm))
  ;; Swap STATE-ELEMENTS pointers if necessary after a
  ;; computation. This is only relevant for a QVM with a PURE-STATE
  ;; state.
  (when (requires-swapping-amps-p (state qvm))
    (swap-internal-amplitude-pointers (state qvm))))

(defun run-program (num-qubits program)
  "Run the program PROGRAM on a QVM of NUM-QUBITS qubits."
  (check-type num-qubits unsigned-byte)
  (check-type program quil:parsed-program)
  (assert (>= num-qubits (quil:qubits-needed program))
          (num-qubits)
          "The program being run requires more qubits than the ~D specified."
          num-qubits)
  (let ((qvm (make-qvm num-qubits
                       :classical-memory-model
                       (memory-descriptors-to-qvm-memory-model
                        (quil:parsed-program-memory-definitions program)))))
    (load-program qvm program)
    (run qvm)))
