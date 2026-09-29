"""Stop processes carrying one EFTrix execution workspace's environment token.

This is a runtime resource helper, not a scientific result or a saved job state.
Linux pidfds keep signals tied to the process inspected even if a PID is reused.
macOS has no pidfd; there the token is read again immediately before every
signal, so a signal only reaches a process that still carries the token.
macOS withholds the environment of Apple platform binaries such as /bin/sh
from other processes, so such descendants cannot be identified by the token.
"""

import ctypes
import os
import select
import signal
import struct
import sys
import time


KEY = b"EFTRIX_EXECUTION_TOKEN="


def marked_processes(token):
    marked = []
    uid = os.getuid()
    for entry in os.scandir("/proc"):
        if not entry.name.isdecimal() or int(entry.name) == os.getpid():
            continue
        pid = int(entry.name)
        try:
            descriptor = os.pidfd_open(pid)
        except (ProcessLookupError, PermissionError):
            continue
        try:
            environment = f"/proc/{pid}/environ"
            if os.stat(environment).st_uid != uid:
                continue
            with open(environment, "rb") as stream:
                values = stream.read().split(b"\0")
            if KEY + token in values:
                marked.append((pid, descriptor))
                descriptor = None
        except (FileNotFoundError, ProcessLookupError, PermissionError):
            pass
        finally:
            if descriptor is not None:
                os.close(descriptor)
    return marked


def stop_marked(token):
    known = {}
    try:
        for signum in (signal.SIGTERM, signal.SIGKILL):
            deadline = time.monotonic() + 1.5
            while True:
                for pid, descriptor in list(known.items()):
                    if select.select([descriptor], [], [], 0)[0]:
                        os.close(descriptor)
                        del known[pid]
                for pid, descriptor in marked_processes(token):
                    if pid in known:
                        os.close(descriptor)
                    else:
                        known[pid] = descriptor
                if not known:
                    return True
                for descriptor in known.values():
                    try:
                        signal.pidfd_send_signal(descriptor, signum)
                    except ProcessLookupError:
                        pass
                if time.monotonic() >= deadline:
                    break
                time.sleep(0.05)
        time.sleep(0.05)
        for pid, descriptor in list(known.items()):
            if select.select([descriptor], [], [], 0)[0]:
                os.close(descriptor)
                del known[pid]
        for pid, descriptor in marked_processes(token):
            if pid in known:
                os.close(descriptor)
            else:
                known[pid] = descriptor
        return not known
    finally:
        for descriptor in known.values():
            os.close(descriptor)


CTL_KERN = 1
KERN_ARGMAX = 8
KERN_PROCARGS2 = 49


def darwin_libraries():
    libc = ctypes.CDLL(None, use_errno=True)
    libproc = ctypes.CDLL("/usr/lib/libproc.dylib", use_errno=True)
    return libc, libproc


def darwin_sysctl(libc, name, size):
    mib = (ctypes.c_int * len(name))(*name)
    buffer = ctypes.create_string_buffer(size)
    length = ctypes.c_size_t(size)
    if libc.sysctl(mib, len(name), buffer, ctypes.byref(length), None, 0) != 0:
        return None
    return buffer.raw[:length.value]


def darwin_environment(libc, argmax, pid):
    """Environment strings of a process owned by this user, or None."""
    data = darwin_sysctl(libc, (CTL_KERN, KERN_PROCARGS2, pid), argmax)
    if data is None or len(data) < 4:
        return None
    argc = struct.unpack_from("i", data)[0]
    position = data.find(b"\0", 4)
    if position < 0:
        return None
    while position < len(data) and data[position] == 0:
        position += 1
    strings = data[position:].split(b"\0")
    return strings[argc:]


def darwin_marked(libc, libproc, argmax, token):
    count = libproc.proc_listallpids(None, 0)
    if count <= 0:
        raise OSError("process listing unavailable")
    pids = (ctypes.c_int * (2 * count))()
    count = libproc.proc_listallpids(pids, ctypes.sizeof(pids))
    if count <= 0:
        raise OSError("process listing unavailable")
    marked = []
    for pid in pids[:count]:
        if pid <= 0 or pid == os.getpid():
            continue
        environment = darwin_environment(libc, argmax, pid)
        if environment is not None and KEY + token in environment:
            marked.append(pid)
    return marked


def darwin_stop_marked(token):
    libc, libproc = darwin_libraries()
    argmax = struct.unpack("i", darwin_sysctl(libc, (CTL_KERN, KERN_ARGMAX), 4))[0]
    for signum in (signal.SIGTERM, signal.SIGKILL):
        deadline = time.monotonic() + 1.5
        while True:
            marked = darwin_marked(libc, libproc, argmax, token)
            if not marked:
                return True
            for pid in marked:
                environment = darwin_environment(libc, argmax, pid)
                if environment is None or KEY + token not in environment:
                    continue
                try:
                    os.kill(pid, signum)
                except ProcessLookupError:
                    pass
            if time.monotonic() >= deadline:
                break
            time.sleep(0.05)
    time.sleep(0.05)
    return not darwin_marked(libc, libproc, argmax, token)


def darwin_probe():
    libc, libproc = darwin_libraries()
    argmax = struct.unpack("i", darwin_sysctl(libc, (CTL_KERN, KERN_ARGMAX), 4))[0]
    environment = darwin_environment(libc, argmax, os.getpid())
    if environment is None or libproc.proc_listallpids(None, 0) <= 0:
        raise OSError("process environment unavailable")


def main():
    darwin = sys.platform == "darwin"
    if sys.argv[1:] == ["--probe"]:
        try:
            if darwin:
                darwin_probe()
            else:
                descriptor = os.pidfd_open(os.getpid())
                signal.pidfd_send_signal(descriptor, 0)
                os.close(descriptor)
            return 0
        except (AttributeError, OSError, TypeError, struct.error):
            return 2
    if len(sys.argv) != 2 or not sys.argv[1]:
        return 2
    token = sys.argv[1].encode("ascii")
    return 0 if (darwin_stop_marked(token) if darwin else stop_marked(token)) else 1


if __name__ == "__main__":
    sys.exit(main())
