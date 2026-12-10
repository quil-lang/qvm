;;;; dqvm2.asd
;;;;
;;;; Author: Juan M. Bello-Rivas

(defsystem #:dqvm2
  :description "Rigetti Distributed Quantum Virtual Machine"
  :author "Juan M. Bello Rivas <jbellorivas@rigetti.com>, Robert Smith <robert@rigetti.com>, Lauren Capelluto <lauren@rigetti.com>"
  :licence "Apache License 2.0 (See LICENSE.txt)"
  :depends-on (
               ;; General utilities
               #:alexandria
               ;; MPI bindings
               #:cl-mpi
               #:cffi
               ;; Quil parsing
               (:version #:cl-quil/frontend "1.26.0")
               ;; Logging
               #:cl-syslog
               ;; Matrix algebra
               #:magicl/ext-blas
               ;; Quantum virtual machine
               #:qvm
               ;; Allocation of C vectors
               (:version #:static-vectors "1.8.3")
               ;; Finalizers and portable GC calls
               #:trivial-garbage
               #+sbcl
               #:sb-sprof
               )
  :defsystem-depends-on (#:cl-mpi-asdf-integration)
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "utilities")
               (:file "permutation")
               (:mpi-wrapper-file "mpi-wrapper")
               (:file "mpi")
               (:file "logging")
               (:file "global-addresses")
               (:file "addresses")
               (:file "exchange-workspace")
               (:file "distributed-qvm")
               (:file "linear-algebra")
               (:file "sendrecv")
               (:file "measurement")
               (:file "apply-distributed-gate")
               (:file "transition")
               (:file "entry-point"))
  :in-order-to ((asdf:test-op (asdf:test-op #:dqvm2-tests))))
