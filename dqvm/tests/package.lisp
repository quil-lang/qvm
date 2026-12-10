;;;; tests/package.lisp
;;;;
;;;; Author: Juan M. Bello-Rivas

(fiasco:define-test-package #:dqvm2-tests
  (:use #:dqvm2)
  (:local-nicknames (#:quil #:cl-quil.frontend))

  (:export
   #:run-dqvm2-tests))
