;;;; src/apply-gate.lisp
;;;;
;;;; Author: Robert Smith

(in-package #:qvm)

;;; This file implements the functionality for applying operators to
;;; different quantum STATEs using the protocol defined by
;;; APPLY-GATE-TO-STATE.  If a new quantum STATE is defined, define new
;;; protocol methods for that STATE type.

;;; Warm the cache when compiling, so that loading the QVM doesn't run
;;; the compiler.
(precompile-apply-matrix-operator-functions)

(defun %evolve-pure-state-stochastically (kraus-map state qubits)
  " Uniformly at random select one of the kraus operators in KRAUS-MAP to apply for the PURE-STATE STATE. Randomly select one of the Kraus operators by inverse transform sampling (cf [1]): We divide the unit interval [0,1] into n bins where the j-th bin size equals the probability p_j with which the j-th Kraus operator k_j should be applied. We know that the Kraus operators are normalized such that p_j = <psi|k_j^H k_j |psi> where x^H denotes hermitian conjugation of x and can therefore perform this sampling lazily: 
First generate a uniformly sampled random number r in [0,1]. Next, find j such that
  
         sum_{k=1}^{j-1} p_k < r <= sum_{k=1}^{j} p_k
  
 This is possible by evaluating only all p_k for k<=j. Then pick this j as the choice of Kraus operator to apply.
 [1]: https://en.wikipedia.org/wiki/Inverse_transform_sampling"
  (check-type state pure-state)
  (let* ((r (random 1.0d0))
         (summed 0.0d0))
    (loop :for kraus-thing :in kraus-map
          :for kj := (adt:match superoperator kraus-thing
                                ((single-kraus U) U)
                                (_ (error "The elements of KRAUS-MAP must be SINGLE-KRAUS.")))
          :do
             (replace (%trial-amplitudes state) (state-elements state))
             (apply-matrix-operator (magicl-matrix-to-quantum-operator (quil:gate-matrix kj))
                                    (%trial-amplitudes state)
                                    (apply #'nat-tuple qubits))
             (incf summed (psum #'probability (%trial-amplitudes state)))
          :until (>= summed r))
    (rotatef (state-elements state) (%trial-amplitudes state))
    (normalize-wavefunction (state-elements state))))


(defun apply-factored-density-action (factors state qubits ghost-qubits)
  "Apply each Kraus pair in FACTORS to the columns and rows of STATE and sum the results. A single pair acts in place without workspace."
  (let ((rho (state-elements state))
        (columns (apply #'nat-tuple qubits))
        (rows (apply #'nat-tuple ghost-qubits)))
    (declare (type quantum-state rho))
    (flet ((apply-factor (pair vec)
             (apply-matrix-operator (cdr pair) vec columns)
             (apply-matrix-operator (car pair) vec rows))
           (add-into (dst src)
             (declare (type quantum-state dst src) #.*optimize-dangerously-fast*)
             (pdotimes (i (length dst)) (incf (aref dst i) (aref src i)))))
      (cond
        ((endp (rest factors)) (apply-factor (first factors) rho))
        (t
         (let ((sum (density-workspace state 'temporary-state)))
           (copy-wavefunction rho sum)
           (apply-factor (first factors) sum)
           (loop :for (factor . more) :on (rest factors)
                 :do (cond
                       (more
                        (let ((work (density-workspace state 'kraus-work)))
                          (copy-wavefunction rho work)
                          (apply-factor factor work)
                          (add-into sum work)))
                       (t ; The last term can overwrite the input.
                        (apply-factor factor rho)
                        (add-into rho sum))))))))))

(defun %evolve-density-matrix-with-superoperator (gate state qubits &rest parameters)
  "Apply GATE, a Quil gate or superoperator, to the row-major density matrix in STATE on QUBITS (in Quil argument order)."
  (let* ((rows (mapcar (alexandria:curry #'+ (num-qubits state)) qubits))
         (matrices (density-kraus-matrices gate parameters (ash 1 (length qubits))))
         (action (cached-kraus-data (state-kraus-cache state) gate matrices #'make-density-action)))
    (etypecase action
      (quantum-operator
       (apply-matrix-operator action (state-elements state)
                              (apply #'nat-tuple (append rows qubits))))
      (list (apply-factored-density-action action state qubits rows))))
  state)

(defun convert-to-kraus-list (kraus-ops)
  "Converts a list of magicl matrices KRAUS-OPS to a SUPEROPERATOR KRAUS-LIST, which is a list of SINGLE-KRAUS."
  (check-kraus-ops kraus-ops)
  (kraus-list (mapcar #'ensure-superoperator kraus-ops)))

(defgeneric apply-gate-to-state (gate state qubits &rest parameters)
  (:documentation "Apply a gate GATE to the state STATE on the sub-Hilbert space defined by the NAT-TUPLE of qubit indexes QUBITS. PARAMETERS is a list of numeric parameters passed to a dynamic gate.")
  
  ;; Gates of all kinds, including those with modifiers, are applied
  ;; to pure states according to the plans of their matrices.
  ;;
  ;; TODO: A SEQUENCE-GATE could also be applied one gate of its
  ;; sequence at a time. A relatively complex sequence gate may have a
  ;; matrix that is far too large to handle.
  (:method ((gate quil:gate) (state pure-state) qubits &rest parameters)
    (apply-operator-plan (gate-operator-plan gate parameters)
                         (state-elements state)
                         (apply #'nat-tuple qubits)))
  
  (:method ((gate compiled-matrix-gate-application) 
            (state pure-state) qubits &rest parameters)
    (declare (ignore qubits))
    (assert (null parameters) (parameters) "Parameters don't make sense for a COMPILED-MATRIX-GATE-APPLICATIONs.")
    (funcall (compiled-gate-apply-operator gate)
             (compiled-matrix gate)
             (state-elements state)))
  
  (:method ((gate compiled-inlined-matrix-gate-application) 
            (state pure-state) qubits &rest parameters)
    (declare (ignore qubits))
    (assert (null parameters) (parameters) "Parameters don't make sense for a COMPILED-INLINED-MATRIX-GATE-APPLICATIONs.")
    (funcall (compiled-gate-apply-operator gate)
             (state-elements state)))
  
  (:method ((gate compiled-permutation-gate-application) 
            (state pure-state) qubits &rest parameters)
    (declare (ignore qubits))
    (assert (null parameters) (parameters) "Parameters don't make sense for a COMPILED-PERMUTATION-GATE-APPLICATIONs.")
    (funcall (compiled-gate-apply-operator gate) (state-elements state)))
  
  (:method ((gate superoperator) (state pure-state) qubits &rest parameters)
    ;; Apply a superoperator GATE to a PURE-STATE STATE using
    ;; stochastic pure state evolution.
    (declare (ignore parameters))
    (adt:match superoperator gate
               ((kraus-list kraus-map)
                (%evolve-pure-state-stochastically kraus-map 
                                                   state
                                                   qubits))
               ((single-kraus kraus-operator)
                (prog1 (apply-gate-to-state kraus-operator state qubits)  
                  (normalize-wavefunction (state-elements state))))))
  
  (:method ((gate superoperator) (state density-matrix-state) qubits &rest parameters)
    (adt:match superoperator gate
      ((kraus-list ks)
       (if (endp ks) state
           (apply #'%evolve-density-matrix-with-superoperator gate state qubits parameters)))
      ((single-kraus u)
       (apply #'%evolve-density-matrix-with-superoperator u state qubits parameters))))
  
  (:method ((gate quil:gate) (state density-matrix-state) qubits &rest parameters)
    (apply #'%evolve-density-matrix-with-superoperator gate state qubits parameters)))
