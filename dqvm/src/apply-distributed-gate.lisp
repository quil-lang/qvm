;;;; src/apply-distributed-gate.lisp
;;;;
;;;; Author: Juan M. Bello-Rivas

(in-package #:dqvm2)

(defun apply-distributed-gate (qvm instr &key (blocks-per-chunk (blocks-per-chunk qvm)))
  (check-type blocks-per-chunk (integer 1))
  (let* ((addresses (addresses qvm))
         (current (permutation addresses))
         (qubits (mapcar #'quil:qubit-index (quil:application-arguments instr)))
         (dimension (ash 1 (length qubits)))
         (matrix (apply #'quil:gate-matrix (quil:gate-application-gate instr)
                        (mapcar (lambda (p) (qvm::force-parameter p qvm))
                                (quil:application-parameters instr)))))
    (unless (and (= dimension (magicl:nrows matrix) (magicl:ncols matrix))
                 (<= dimension (block-size addresses))
                 (alexandria:setp qubits)
                 (every (lambda (q) (< q (number-of-qubits qvm))) qubits))
      (error 'qvm:invalid-instruction-encountered :instruction instr
             :because "The gate needs distinct, valid qubits and a matrix that fits the DQVM block size."))
    ;; Keep the current layout for unrelated qubits. In particular, a gate
    ;; already on local qubits must not bring previously displaced qubits back.
    (let* ((physical-qubits (mapcar (lambda (q) (apply-inverse-permutation current q)) qubits))
           (permutation (gate-permutation physical-qubits))
           (input (redistribute-to-scratch qvm permutation blocks-per-chunk)))
      (compute-matrix-vector-products matrix input (amplitudes qvm) 0 (length input))
      (unless (is-identity-permutation-p permutation)
        (update-permutation (compose-permutations current permutation) addresses)))
    qvm))
