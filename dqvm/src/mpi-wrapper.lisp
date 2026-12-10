;;;; MPI operations not provided by cl-mpi. Compile with the same mpicc as
;;;; cl-mpi: handles, status sentinels and file offsets are MPI ABI types.

(include "mpi.h")
(in-package #:dqvm2)

(defwrapper* dqvm-address-size :int ()
  "return sizeof(MPI_Aint);")

(defwrapper* dqvm-indexed-request :int
    ((buffer :pointer) (count :int) (offsets ("const MPI_Aint *" :pointer))
     (width :int) (sendp :int) (peer :int) (tag :int) (comm ("MPI_Comm" mpi:mpi-comm))
     (request ("MPI_Request *" :pointer)))
  "MPI_Datatype type, amplitude = width == 2 * sizeof(float) ? MPI_C_FLOAT_COMPLEX : MPI_C_DOUBLE_COMPLEX;"
  "int rc = MPI_Type_create_hindexed_block(count, 1, offsets, amplitude, &type);"
  "if (rc != MPI_SUCCESS) return rc;"
  "rc = MPI_Type_commit(&type);"
  "if (rc == MPI_SUCCESS)"
  "  rc = sendp ? MPI_Isend(buffer, 1, type, peer, tag, comm, request)"
  "             : MPI_Irecv(buffer, 1, type, peer, tag, comm, request);"
  "int freed = MPI_Type_free(&type);"
  "return rc == MPI_SUCCESS ? freed : rc;")

(defwrapper* dqvm-wait-all :int ((count :int) (requests ("MPI_Request *" :pointer)))
  "return MPI_Waitall(count, requests, MPI_STATUSES_IGNORE);")

(defwrapper* dqvm-sum-probability :int
    ((local :double) (total ("double *" :pointer)) (comm ("MPI_Comm" mpi:mpi-comm)))
  "return MPI_Allreduce(&local, total, 1, MPI_DOUBLE, MPI_SUM, comm);")

(defwrapper* dqvm-file-handle-size :int ()
  "return sizeof(MPI_File);")

(defwrapper* dqvm-file-open :int
    ((comm ("MPI_Comm" mpi:mpi-comm)) (name :string) (writep :int) (file ("MPI_File *" :pointer)))
  "int mode = writep ? (MPI_MODE_CREATE | MPI_MODE_WRONLY) : MPI_MODE_RDONLY;"
  "return MPI_File_open(comm, name, mode, MPI_INFO_NULL, file);")

(defwrapper* dqvm-file-close :int ((file ("MPI_File *" :pointer)))
  "return MPI_File_close(file);")

(defwrapper* dqvm-file-check-size :int
    ((file ("MPI_File *" :pointer)) (writep :int) (size :long-long)
     (comm ("MPI_Comm" mpi:mpi-comm)) (matches ("int *" :pointer)))
  "*matches = 1;"
  "if (writep) return MPI_File_set_size(*file, size);"
  "MPI_Offset actual;"
  "int rc = MPI_File_get_size(*file, &actual);"
  "if (rc != MPI_SUCCESS) return rc;"
  "int local = actual == size;"
  "return MPI_Allreduce(&local, matches, 1, MPI_INT, MPI_MIN, comm);")

(defwrapper* dqvm-file-transfer :int
    ((file ("MPI_File *" :pointer)) (writep :int) (offset :long-long) (buffer :pointer) (nbytes :int))
  "MPI_Status status;"
  "int count, rc = writep ? MPI_File_write_at_all(*file, offset, buffer, nbytes, MPI_BYTE, &status)"
  "                       : MPI_File_read_at_all(*file, offset, buffer, nbytes, MPI_BYTE, &status);"
  "if (rc != MPI_SUCCESS) return rc;"
  "rc = MPI_Get_count(&status, MPI_BYTE, &count);"
  "if (rc != MPI_SUCCESS) return rc;"
  "return count == nbytes ? MPI_SUCCESS : MPI_ERR_TRUNCATE;")
