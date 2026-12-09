;;;; bench/benchmark-compat.lisp
;;;;
;;;; A small compatibility shim that reimplements the subset of the
;;;; (now defunct) old TRIVIAL-BENCHMARK API that QVM's benchmark
;;;; suite depends on:
;;;;
;;;;   BENCHMARK:DEFINE-BENCHMARK-PACKAGE
;;;;   BENCHMARK:DEFINE-BENCHMARK
;;;;   BENCHMARK:WITH-BENCHMARK-SAMPLING
;;;;   BENCHMARK:RUN-PACKAGE-BENCHMARKS
;;;;   BENCHMARK:REPORT
;;;;   BENCHMARK:RESET
;;;;
;;;; Quicklisp's "trivial-benchmark" system used to provide a
;;;; FiveAM-like suite-based benchmarking framework with this API.
;;;; It has since been replaced in Quicklisp by an unrelated library
;;;; of the same name (currently maintained by Shinmera), which only
;;;; provides low-level timer/sampler primitives
;;;; (TRIVIAL-BENCHMARK:TIMER, TRIVIAL-BENCHMARK:WITH-SAMPLING, etc.)
;;;; and no longer has any notion of named/registered benchmarks or
;;;; benchmark packages.
;;;;
;;;; This file reconstructs just enough of the old API, implemented
;;;; atop the new TRIVIAL-BENCHMARK primitives, to keep QVM's
;;;; benchmark suite (see bench/package.lisp, bench/suite.lisp, and
;;;; bench/quil-files.lisp) working without further modification.

(defpackage #:benchmark
  (:use #:cl)
  (:local-nicknames (#:trivial-benchmark #:org.shirakumo.trivial-benchmark))
  (:export
   #:define-benchmark-package
   #:define-benchmark
   #:with-benchmark-sampling
   #:run-package-benchmarks
   #:report
   #:reset
   #:*current-timer*))

(in-package #:benchmark)

(defvar *benchmark-registry* (make-hash-table :test 'eq)
  "Maps package objects to a list of the names of benchmark functions defined within them,
in order of definition.")

(defvar *current-timer* nil
  "Bound to the TRIVIAL-BENCHMARK:TIMER currently being sampled into by WITH-BENCHMARK-SAMPLING.
Only valid during the dynamic extent of a benchmark run by RUN-PACKAGE-BENCHMARKS.")

(defmacro define-benchmark-package (name &rest options)
  "Like CL:DEFPACKAGE, but additionally registers NAME as a package whose
DEFINE-BENCHMARK forms should be tracked for RUN-PACKAGE-BENCHMARKS.

Unlike CL:DEFPACKAGE, the resulting package always (transitively) uses
COMMON-LISP and #:BENCHMARK, even if OPTIONS specifies its own :USE clause
that omits them, matching the behavior of the old
TRIVIAL-BENCHMARK:DEFINE-BENCHMARK-PACKAGE (which made DEFINE-BENCHMARK,
RUN-PACKAGE-BENCHMARKS, REPORT, etc. available unqualified)."
  (let* ((use-option (find :use options :key #'car))
         (other-options (remove use-option options))
         (used-packages (list* :cl :benchmark (rest use-option))))
    `(progn
       (defpackage ,name
         (:use ,@used-packages)
         ,@other-options)
       (setf (gethash (find-package ',name) *benchmark-registry*) '())
       (find-package ',name))))

(defmacro define-benchmark (name lambda-list &body body)
  "Defines a benchmark named NAME (a normal function of LAMBDA-LIST), and registers it
with the package it is interned in so that RUN-PACKAGE-BENCHMARKS can find it."
  `(progn
     (defun ,name ,lambda-list ,@body)
     (let ((package (symbol-package ',name)))
       (setf (gethash package *benchmark-registry*)
             (append (remove ',name (gethash package *benchmark-registry*))
                     (list ',name))))
     ',name))

(defmacro with-benchmark-sampling (&body body)
  "Runs BODY once, recording timing/profiling samples into *CURRENT-TIMER*,
which must be bound (see RUN-PACKAGE-BENCHMARKS)."
  `(trivial-benchmark:with-sampling (*current-timer*)
     ,@body))

(defun run-package-benchmarks (&key package (verbose nil))
  "Runs every benchmark registered (via DEFINE-BENCHMARK) in PACKAGE (a package
designator), returning a hash table mapping benchmark name symbol to an alist of
 (metric-name . stats-plist), where STATS-PLIST has the shape
 (:total <n> :minimum <n> :maximum <n> :median <n> :average <n> :deviation <n>)."
  (let* ((pkg (find-package package))
         (names (gethash pkg *benchmark-registry*))
         (results (make-hash-table :test 'eql)))
    (dolist (name names)
      (when verbose
        (format t "~&Running benchmark ~A...~%" name))
      (let ((*current-timer* (make-instance 'trivial-benchmark:timer)))
        (funcall name)
        (setf (gethash name results)
              (loop :for metric :in (trivial-benchmark:metric-types *current-timer*)
                    :collect (cons metric
                                   (loop :for computation :in trivial-benchmark:*default-computations*
                                         :append (list computation
                                                       (trivial-benchmark:compute
                                                        computation
                                                        (trivial-benchmark:samples *current-timer* metric)))))))))
    results))

(defun report (results &key (stream t))
  "Prints a human-readable report of RESULTS, as returned by RUN-PACKAGE-BENCHMARKS, to STREAM."
  (maphash (lambda (name metrics)
             (format stream "~&~A:~%" name)
             (dolist (metric metrics)
               (format stream "  ~A:~%" (car metric))
               (loop :for (computation value) :on (cdr metric) :by #'cddr
                     :do (format stream "    ~A: ~A~%" computation value))))
           results)
  results)

(defun reset (timer)
  "Resets TIMER (a TRIVIAL-BENCHMARK:TIMER), clearing all recorded samples."
  (trivial-benchmark:reset timer))
