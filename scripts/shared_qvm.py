#!/usr/bin/env python3

### shared_qvm.py
###
### Author: Robert Smith
###
### Copyright (c) 2017 Rigetti Computing

### This file shows a minimal example of how to use the --shared
### option with QVM from Python. Start the QVM with
###
###     qvm -S --shared NAME --qubits 4
###
### and then run
###
###     python3 shared_qvm.py NAME

import ctypes
import json
import mmap
import socket
import sys
import urllib.request

import numpy as np
import posix_ipc as pos

QVM_URL = 'http://127.0.0.1:5000'


def query_length_offset(name):
    with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as s:
        s.connect('/tmp/' + name)
        s.sendall(b'?')
        message = s.recv(4096).decode('ascii')
    length, offset = message.split(',')
    return int(length), int(offset)


def retrieve_wavefunction(name):
    length, offset = query_length_offset(name)
    shm = pos.SharedMemory(name)
    m = mmap.mmap(shm.fd, shm.size)
    shm.close_fd()
    return np.frombuffer(m, dtype=np.complex128, count=length, offset=offset)


def run_for_effect(quil):
    request = urllib.request.Request(
        QVM_URL,
        data=json.dumps({'type': 'run-for-effect', 'quil-instructions': quil}).encode('utf-8'),
        headers={'Content-Type': 'application/json'})
    with urllib.request.urlopen(request) as response:
        return response.read()


# Example use of this interface.
if __name__ == '__main__':
    if len(sys.argv) != 2:
        print('Syntax: shared_qvm.py <name>')
        sys.exit(1)
    name = sys.argv[1]
    wf = retrieve_wavefunction(name)

    print("Initial wavefunction:")
    print(wf)
    print("Initializing to W state.")
    wf[0b0000] = 0j
    wf[0b0001] = (1+0j)/np.sqrt(4)
    wf[0b0010] = (1+0j)/np.sqrt(4)
    wf[0b0100] = (1+0j)/np.sqrt(4)
    wf[0b1000] = (1+0j)/np.sqrt(4)
    print(wf)
    quil = "\n".join("X {}".format(q) for q in range(4))
    print("Evolving with X3X2X1X0 via QVM. Quil program is:")
    print(quil)
    run_for_effect(quil)
    print("Printing evolved state.")
    for b in range(len(wf)):
        if not np.isclose(wf[b], 0j):
            print("{0:04b} => {1}".format(b, wf[b]))
