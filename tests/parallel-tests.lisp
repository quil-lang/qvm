;;;; tests/parallel-tests.lisp
;;;;
;;;; Author: John Lapeyre

(in-package #:qvm-tests)

(deftest test-changing-number-of-workers ()
  "Test that preparing for parallelization is idempotent only if the number of workers does not change.

More precisely, idempotent in side-effects. The function PREPARE-FOR-PARALLELIZATION is called only for side effects."
  (qvm:prepare-for-parallelization 1)
  (if (< (count-logical-cores) 2)
      (is lparallel:*kernel*) ; For one core, we only check that the thread pool is created.
      (let* ((save-kernel-1 lparallel:*kernel*)
             (num-workers-1 (lparallel:kernel-worker-count))
             (save-kernel-1-again (progn (qvm:prepare-for-parallelization 1)
                                        lparallel:*kernel*))
             (save-kernel-2 (progn (qvm:prepare-for-parallelization 2)
                                   lparallel:*kernel*))
             (num-workers-2 (lparallel:kernel-worker-count)))
        (is (= num-workers-1 1)) ; Was one worker actually created ?
        (is (= num-workers-2 2)) ; Were two workers actually created ?
        (is (eq save-kernel-1 save-kernel-1-again)) ; Was the second preparation a no-op ?
        (is (not (eq save-kernel-1 save-kernel-2)))))) ; Did the third preparation create a new worker pool ?

(deftest test-qaoa-landscape-examples ()
  "The serial and parallel QAOA landscape examples start each point from the zero state, and respect the lower bound of the angles."
  (let* ((graph (qvm-examples::line-graph 2))
         (shots 2000)
         (tolerance (* 5 (sqrt (/ 1/4 shots)))))
    (flet ((exact-cut (angle)
             ;; The expected cut weight when both angles are ANGLE.
             (multiple-value-bind (qvm beta gamma) (qvm-examples::produce-qvm-for-qaoa-problem graph)
               (setf (qvm::dereference-mref qvm beta) angle
                     (qvm::dereference-mref qvm gamma) angle)
               (run qvm)
               (loop :for i :below (length (qvm::amplitudes qvm))
                     :sum (* (qvm:probability (aref (qvm::amplitudes qvm) i))
                             (qvm-examples::cut-weight graph i))))))
      ;; At gamma = 0 the state is uniform, so half of the samples cut
      ;; the edge.
      (dolist (landscape (list (qvm-examples::qaoa-serial graph 5 :shots shots)
                               (qvm-examples::qaoa-parallel graph 5 :shots shots)))
        (dotimes (row 5)
          (is (< (abs (- 1/2 (aref landscape row 0))) tolerance))))
      ;; A one-point landscape is at the lower bound of the angles.
      (let ((angle (alexandria:extremum '(0.3d0 0.5d0 0.7d0 1.0d0) #'>
                                        :key (lambda (a) (abs (- 1/2 (exact-cut a)))))))
        (is (< (* 2 tolerance) (abs (- 1/2 (exact-cut angle)))))
        (dolist (qaoa (list #'qvm-examples::qaoa-serial #'qvm-examples::qaoa-parallel))
          (let ((landscape (funcall qaoa graph 1 :shots shots
                                                 :start-range angle
                                                 :end-range (+ angle 1))))
            (is (< (abs (- (exact-cut angle) (aref landscape 0 0))) tolerance))))))))

(deftest test-call-on-ranges-in-parallel ()
  "CALL-ON-RANGES-IN-PARALLEL returns the results of its calls in order, signals their errors, and returns only when all of them have finished, even if the caller's own call exits nonlocally."
  (let ((ranges (qvm::subdivide 1000 7))
        (lock (bt:make-lock))
        (finished 0))
    (is (equalp (coerce ranges 'vector)
                (qvm::call-on-ranges-in-parallel #'cons ranges)))
    (signals error
      (qvm::call-on-ranges-in-parallel (lambda (start end)
                                         (declare (ignore end))
                                         (when (= start (car (alexandria:lastcar ranges)))
                                           (error "The last call failed.")))
                                       ranges))
    ;; The first call is made by the caller.
    (catch 'exit
      (qvm::call-on-ranges-in-parallel (lambda (start end)
                                         (declare (ignore end))
                                         (when (zerop start)
                                           (throw 'exit nil))
                                         (sleep 0.05)
                                         (bt:with-lock-held (lock)
                                           (incf finished)))
                                       ranges))
    (is (= (1- (length ranges)) finished))))
