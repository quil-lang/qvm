;;;; src/globals.lisp
;;;;
;;;; Author: Nikolas Tezak
;;;;         Robert Smith

(in-package #:qvm-app)

(defvar *qubit-limit* nil)              ; Maximum no. of qubits.
(defvar *num-workers* nil)
(defvar *time-limit* nil)
(defvar *app* nil)
(defvar *debug* nil)

(global-vars:define-global-var **persistent-wavefunction** nil)
(global-vars:define-global-var **persistent-wavefunction-finalizer** (constantly nil))
(global-vars:define-global-var **persistent-wavefunction-lock** (bt:make-lock "Persistent wavefunction lock")
  "A lock that serializes the requests that use the persistent wavefunction.")

(defparameter *max-request-octets* (* 16 1024 1024)
  "The largest request body, in octets, that the server accepts.")

(defparameter *max-results* (expt 10 8)
  "The largest number of trials, and of values such as measured bits, that a request may ask for.")

(defparameter *octets-per-request-octet* 120
  "An estimate of the number of octets of memory needed to parse each octet of a request.")

(defparameter *octets-per-result* 48
  "An estimate of the number of octets of memory needed for each value, such as a measured bit, that a request returns.")

(defvar *memory-budget* nil
  "The number of octets of memory that the requests being handled at once may use, or NIL if unlimited.")

(global-vars:define-global-var **memory-reserved** 0
  "The number of octets of *MEMORY-BUDGET* that requests have reserved.")
(global-vars:define-global-var **memory-lock** (bt:make-lock "Memory budget lock")
  "A lock that protects **MEMORY-RESERVED**.")

(defparameter *allocation-descriptions* '(("native" . qvm:lisp-allocation)
                                          ("foreign" . request-c-allocation))
  "Association list of allocation descriptions.")

(defvar *allocation-description* 'qvm:lisp-allocation "Default allocation description.")

(global-vars:define-global-var **default-allocation**
    (lambda (n) (make-instance *allocation-description* :length n)))

(deftype simulation-method ()
  "Available QVM simulation methods."
  `(member pure-state full-density-matrix))

(defvar *simulation-method*  nil
  "The active QVM simulation method.

This is set once upon initialization of the QVM and is controlled by the --similation-method option")

(defvar *shared-memory-object-name* nil
  "The name of the POSIX shared memory object, or nil if none is present.")

(defvar *logger* (make-instance 'cl-syslog:rfc5424-logger
                                :app-name "qvm"
                                :facility ':local0
                                :log-writer (cl-syslog:null-log-writer))
  "The CL-SYSLOG logger instance.")
