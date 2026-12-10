# Build and run the QVM in a self-contained image:
#
#     docker build -t qvm .
#     echo "H 0" | docker run --rm -i qvm      # Run a program from standard input.
#     docker run --rm -p 5000:5000 qvm -S      # Run the server.

FROM ubuntu:24.04

ARG SBCL_VERSION=2.6.11
ARG build_target=qvm

RUN apt-get update \
 && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends \
      bzip2 ca-certificates curl gcc git libblas-dev libc6-dev libffi-dev liblapack-dev make \
 && rm -rf /var/lib/apt/lists/*

RUN curl -fsSL --retry 5 -o /tmp/sbcl.tar.bz2 \
      "https://downloads.sourceforge.net/project/sbcl/sbcl/${SBCL_VERSION}/sbcl-${SBCL_VERSION}-x86-64-linux-binary.tar.bz2" \
 && tar -xjf /tmp/sbcl.tar.bz2 -C /tmp \
 && (cd /tmp/sbcl-${SBCL_VERSION}-x86-64-linux && sh install.sh) \
 && rm -rf /tmp/sbcl.tar.bz2 /tmp/sbcl-${SBCL_VERSION}-x86-64-linux

COPY . /src/qvm
WORKDIR /src/qvm
RUN make clean && make ${build_target} install

EXPOSE 5000

# Inside a container, the server has to listen on all interfaces to be
# reachable through a published port.
ENTRYPOINT ["qvm", "--host", "0.0.0.0"]
