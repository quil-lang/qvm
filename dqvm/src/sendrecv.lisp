;;;; src/sendrecv.lisp
;;;;
;;;; Author: Juan M. Bello-Rivas

(in-package #:dqvm2)

(defun local-permutation-p (permutation addresses)
  ;; Every rank starts on a block boundary. Without remainder blocks its
  ;; entire local vector is also aligned on a power-of-two boundary.
  (let ((local-bits (1- (integer-length
                         (if (zerop (remainder-blocks addresses))
                             (number-of-addresses addresses)
                             (block-size addresses))))))
    (every (lambda (pair) (and (< (car pair) local-bits) (< (cdr pair) local-bits)))
           (permutation-transpositions permutation))))

(defun exchange-chunk (qvm permutation workspace start end)
  (let* ((addresses (addresses qvm))
         (rank (rank addresses))
         (processes (number-of-processes addresses))
         (peers (min processes (number-of-blocks (global-addresses addresses))))
         (block (block-size addresses))
         (regular (* block (blocks-per-process addresses)))
         (remainder (remainder-blocks addresses))
         (input (amplitudes qvm))
         (output (scratch qvm))
         (offsets (exchange-workspace-offsets workspace))
         (links (exchange-workspace-links workspace))
         (heads (exchange-workspace-heads workspace))
         (width qvm::+octets-per-cflonum+)
         (window (exchange-workspace-peer-window workspace)))
    (labels ((source (peer i)
               (physical-owner-and-offset
                (apply-qubit-permutation permutation (physical-address peer i regular block processes))
                regular block processes))
             (receive-offsets (peer)
               (loop for n from 0 for i = (gethash peer heads -1) then (aref links i)
                     until (minusp i)
                     do (setf (aref offsets n) (* width (+ start i)))
                     finally (return n)))
             (send-offsets (peer)
               (let ((n 0)
                     (stop (min end (+ regular (if (< peer remainder) block 0)))))
                 (loop for i from start below stop do
                   (multiple-value-bind (owner offset) (source peer i)
                     (when (= owner rank)
                       (setf (aref offsets n) (* width offset))
                       (incf n))))
                 n)))
      (clrhash heads)
      ;; Bucket this rank's destinations by source in increasing destination
      ;; order. Self-transfers never need an MPI datatype or request.
      (loop for i downfrom (1- (min end (length output))) to start do
        (multiple-value-bind (peer offset) (source rank i)
          (cond ((= peer rank) (setf (aref output i) (aref input offset)))
                (t (setf (aref links (- i start)) (gethash peer heads -1)
                         (gethash peer heads) (- i start))))))
      (cffi:with-pointer-to-vector-data (displacements offsets)
        (cffi:with-pointer-to-vector-data (requests (exchange-workspace-requests workspace))
          (loop for first from 1 below peers by window
                for last = (min peers (+ first window))
                do (let ((pending 0))
                     (flet ((post (count peer sendp)
                              (when (plusp count)
                                ;; MPI consumes the displacement list at type creation;
                                ;; reuse it immediately, even while the request is live.
                                (check-mpi
                                 (dqvm-indexed-request
                                  (static-vector-pointer (if sendp input output))
                                  count displacements width (boolean-bit sendp) peer 0
                                  *standard-communicator* (cffi:mem-aptr requests 'mpi-request pending)))
                                (incf pending))))
                       (loop for distance from first below last
                             for peer = (mod (- rank distance) peers)
                             do (post (receive-offsets peer) peer nil))
                       (loop for distance from first below last
                             for peer = (mod (+ rank distance) peers)
                             do (post (send-offsets peer) peer t))
                       ;; Exact peers and completion before the next window/chunk
                       ;; allow a fixed tag, irrespective of the program counter.
                       (when (plusp pending) (check-mpi (dqvm-wait-all pending requests)))))))))))

(defun redistribute-to-scratch (qvm permutation &optional (blocks-per-chunk (blocks-per-chunk qvm)))
  "Gather into scratch. PERMUTATION maps destination physical addresses to current physical addresses."
  (let* ((addresses (addresses qvm))
         (input (amplitudes qvm))
         (output (scratch qvm)))
    (cond
      ((is-identity-permutation-p permutation) (replace output input))
      ((local-permutation-p permutation addresses)
       (dotimes (i (length output))
         (setf (aref output i) (aref input (apply-qubit-permutation permutation i)))))
      ((plusp (length output))
       (let* ((workspace (or (workspace qvm)
                             (setf (workspace qvm) (make-exchange-workspace addresses (blocks-per-chunk qvm)))))
              (chunk (min (length (exchange-workspace-offsets workspace))
                          (* (block-size addresses) blocks-per-chunk)))
              (max-size (* (block-size addresses)
                           (+ (blocks-per-process addresses) (boolean-bit (plusp (remainder-blocks addresses)))))))
         (loop for start from 0 below max-size by chunk
               do (exchange-chunk qvm permutation workspace start (min max-size (+ start chunk)))))))
    output))
