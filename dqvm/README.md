# The Distributed Quantum Virtual Machine

*Note*: In this directory is an **experimental**, **unsupported**, and **incomplete** version of a pure state quantum virtual machine (QVM) that can be distributed on a compute cluster.

## Running

Install SBCL, Quicklisp, the native dependencies of the `qvm` library (including
BLAS and LAPACK), and an MPI implementation with `mpicc` and `mpiexec` on `PATH`.
The Quicklisp release of `cl-mpi` suffices; DQVM builds its additional bindings
with the same MPI compiler. From this directory:

```sh
./scripts/build-dqvm2-sbcl
printf 'H 0\nCNOT 0 1\n' > bell.quil
mpiexec -n 2 ./dqvm bell.quil
```

Set `SBCL` or `QUICKLISP_SETUP` to override the compiler or the default
`~/quicklisp/setup.lisp`. The executable references native shared libraries,
including the generated wrappers in the ASDF output cache. Keep them available
at the same paths on all nodes and use the launcher for that MPI implementation.
Each rank reads the Quil file (and any includes) and collectively saves the final
state to `wavefunction.dat` in the working directory. Use a shared filesystem
on a cluster.

To run the tests, make the checkout visible to ASDF and compile the suite once
before starting any parallel processes:

```sh
export CL_SOURCE_REGISTRY="$(cd .. && pwd)//:${CL_SOURCE_REGISTRY:-}"
sbcl --non-interactive --load "${QUICKLISP_SETUP:-$HOME/quicklisp/setup.lisp}" \
     --eval '(ql:quickload :dqvm2-tests)'
for n in 1 2 3 4; do
    mpiexec -n "$n" sbcl --non-interactive --load "${QUICKLISP_SETUP:-$HOME/quicklisp/setup.lisp}" \
        --eval '(asdf:test-system :dqvm2)' || exit 1
done
```

When constructing a machine yourself, choose a power-of-two `:block-size` at
least as large as the largest gate matrix dimension. `save-wavefunction` and
`load-wavefunction` are collective: pass the same filename on every rank.
Checkpoints contain native-endian real/imaginary pairs in logical address
order; loading does not require the original block size or rank count.
A size mismatch is reported after all ranks close the file. An unexpected
failure on one rank during transfer aborts the MPI job: other ranks may
already be waiting in a different collective.

The machine keeps its qubit layout between gates. Gates local to a rank need
no MPI transfers. For nonlocal gates, `:blocks-per-chunk` (default 65536)
limits the reusable index workspace, shared by all peers; decrease it to trade
more exchange rounds for less memory. Checkpoint I/O uses contiguous rank
extents rather than issuing a file operation per amplitude.

## History

This project was started by Robert Smith and Lauren Capelluto in February 2018 at Rigetti Computing. It was initially created purely locally using threads with concurrent mailboxes. It was prototyped on a ten node cluster called "rackpup". Each node is a Raspberry Pi Model 3 Model B with a 1.2 GHz quad-core ARM Cortex-A53 and 1 GB of RAM, running on a 64-bit pre-release of Debian.