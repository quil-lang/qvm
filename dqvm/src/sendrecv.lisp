;;;; src/sendrecv.lisp
;;;;
;;;; Author: Juan M. Bello-Rivas

(in-package #:dqvm2)

(defmethod post-mpi-request ((qvm distributed-qvm) all-offsets action requests &key (start 0) end)
  "Post non-blocking MPI_Isend/MPI_Irecv requests for the amplitudes specified in ALL-OFFSETS, to be stored in the scratch array of QVM. The associated MPI_Requests are handled by REQUESTS."
  (check-type all-offsets offset-arrays)
  (check-type action (member send recv))
  (check-type requests requests)

  (let ((number-of-processes (number-of-processes qvm))
        (ptr-data (static-vector-pointer (ecase action
                                           (send (amplitudes qvm))
                                           (recv (scratch qvm))))))

    (loop :with real-end := (or (and end (min end number-of-processes)) number-of-processes)
          :for target-rank :from start :below real-end
          :for offsets := (aref (slot-value all-offsets 'offsets) target-rank)
          :for count := (aref (slot-value all-offsets 'counts) target-rank)
          :when (plusp count) :do

            (check-mpi (dqvm-indexed-request ptr-data count offsets qvm::+octets-per-cflonum+
                                             ;; Exact peers, MPI ordering and WAIT-ALL before the next
                                             ;; chunk allow the same tag even across jumps and loops.
                                             (boolean-bit (eq action 'send)) target-rank 0
                                             *standard-communicator* (get-next-request requests))))))

(defun post-mpi-irecv (qvm all-recv-offsets requests &key (start 0) end)
  "Post non-blocking MPI_Irecv requests for the amplitudes specified in ALL-RECV-OFFSETS, to be stored in the scratch array of QVM. The associated MPI_Requests are handled by REQUESTS."
  (post-mpi-request qvm all-recv-offsets 'recv requests :start start :end end))

(defun post-mpi-isend (qvm all-send-offsets requests &key (start 0) end)
  "Post non-blocking MPI_Isend requests for the amplitudes specified in ALL-SEND-OFFSETS, to be stored in the scratch array of QVM. The associated MPI_Requests are handled by REQUESTS."
  (post-mpi-request qvm all-send-offsets 'send requests :start start :end end))
