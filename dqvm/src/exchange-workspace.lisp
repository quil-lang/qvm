;;;; Scratch space for communicating one chunk of a distributed wavefunction.

(in-package #:dqvm2)

(defvar *default-blocks-per-chunk* (ash 1 16))
(defvar *max-peers-per-round* 32)

(defstruct (exchange-workspace (:constructor %make-exchange-workspace))
  offsets
  links
  (heads (make-hash-table))
  peer-window
  requests)

(defun make-exchange-workspace (addresses blocks-per-chunk)
  (let* ((max-blocks (ceiling (number-of-blocks (global-addresses addresses))
                              (number-of-processes addresses)))
         (capacity (min (* (min max-blocks blocks-per-chunk) (block-size addresses))
                        #x7fffffff))
         (peers (min *max-peers-per-round* (1- (number-of-processes addresses))
                     (1- (number-of-blocks (global-addresses addresses))))))
    (%make-exchange-workspace
     :offsets (make-array capacity :element-type `(signed-byte ,(* 8 (dqvm-address-size))))
     :links (make-array capacity :element-type '(signed-byte 32))
     :peer-window peers
     :requests (make-array (* 2 peers (cffi:foreign-type-size 'mpi-request))
                           :element-type '(unsigned-byte 8)))))
