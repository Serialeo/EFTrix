"""Own the external processes of one EFTrix execution workspace.

This is a runtime resource helper, not a scientific result or a saved job state.
Linux pidfds keep signals tied to the process inspected even if a PID is reused.
On macOS a supervisor holds the unreaped leader of a private process group
until all its live members are gone. Apple platform descendants are included
without inspecting their environment, and the group ID cannot be reused.
Descendants that start a new session are found by the execution token and
signalled through their Darwin audit identity, not a reusable PID alone.
A forked reaper stops the group when the supervisor itself is killed. Every
backend runs with a bound on the size of each file it writes, its own output
streams included, so a runaway backend cannot fill the volume.
"""

import ctypes
import errno
import json
import os
import resource
import select
import signal
import subprocess
import sys
import time


KEY = b"EFTRIX_EXECUTION_TOKEN="
FILE_SIZE_LIMIT = 16 * 1024**3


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


class DarwinShortBSDInfo(ctypes.Structure):
    _fields_ = [(name, ctypes.c_uint32) for name in
                ("pid", "ppid", "pgid", "status")]
    _fields_ += [("comm", ctypes.c_char * 16)]
    _fields_ += [(name, ctypes.c_uint32) for name in
                ("flags", "uid", "gid", "ruid", "rgid", "svuid", "svgid", "reserved")]


class DarwinUniqueInfo(ctypes.Structure):
    _fields_ = [("uuid", ctypes.c_ubyte * 16),
                ("uniqueid", ctypes.c_uint64), ("parent_uniqueid", ctypes.c_uint64),
                ("idversion", ctypes.c_uint32), ("reserved", ctypes.c_uint32 * 5)]


def darwin_pids(kind, value):
    libproc = ctypes.CDLL("/usr/lib/libproc.dylib", use_errno=True)
    # proc_listpids returns bytes, not a PID count.
    while True:
        ctypes.set_errno(0)
        size = libproc.proc_listpids(kind, value, None, 0)
        if size < 0 or (size == 0 and ctypes.get_errno()):
            raise OSError(ctypes.get_errno(), "process group listing failed")
        pids = (ctypes.c_int * (size // ctypes.sizeof(ctypes.c_int) + 32))()
        ctypes.set_errno(0)
        used = libproc.proc_listpids(kind, value, pids, ctypes.sizeof(pids))
        if used < 0 or (used == 0 and ctypes.get_errno()):
            raise OSError(ctypes.get_errno(), "process group listing failed")
        if used < ctypes.sizeof(pids):
            break
    return [pid for pid in pids[:used // ctypes.sizeof(ctypes.c_int)] if pid > 0]


def darwin_pidinfo(pid, flavor, structure):
    libproc = ctypes.CDLL("/usr/lib/libproc.dylib", use_errno=True)
    info = structure()
    ctypes.set_errno(0)
    count = libproc.proc_pidinfo(pid, flavor, 0, ctypes.byref(info), ctypes.sizeof(info))
    if count == 0 and ctypes.get_errno() == errno.ESRCH:
        return None
    if count != ctypes.sizeof(info):
        raise OSError(ctypes.get_errno(), "process identity/status unavailable")
    return info


def darwin_live_group(pgid):
    live = []
    for pid in darwin_pids(2, pgid):  # PROC_PGRP_ONLY
        info = darwin_pidinfo(pid, 13, DarwinShortBSDInfo)
        if info is not None and info.pgid == pgid and info.status != 5:  # SZOMB
            live.append(pid)
    return live


def darwin_environment(pid):
    libc = ctypes.CDLL(None, use_errno=True)
    mib = (ctypes.c_int * 3)(1, 49, pid)  # CTL_KERN, KERN_PROCARGS2
    size = ctypes.c_size_t()
    if libc.sysctl(mib, 3, None, ctypes.byref(size), None, 0) != 0:
        raise OSError(ctypes.get_errno(), "process environment size unavailable")
    buffer = ctypes.create_string_buffer(size.value)
    if libc.sysctl(mib, 3, buffer, ctypes.byref(size), None, 0) != 0:
        raise OSError(ctypes.get_errno(), "process environment unavailable")
    raw = buffer.raw[:size.value]
    argc = ctypes.c_int.from_buffer_copy(raw).value
    position = raw.index(b"\0", ctypes.sizeof(ctypes.c_int)) + 1
    while position < len(raw) and raw[position] == 0:
        position += 1  # executable-path padding
    for _ in range(argc):
        position = raw.index(b"\0", position) + 1
    return raw[position:].split(b"\0")


def darwin_marked_processes(token, pgid):
    marked = {}
    for pid in darwin_pids(4, os.getuid()):  # PROC_UID_ONLY
        if pid == os.getpid():
            continue
        info = darwin_pidinfo(pid, 13, DarwinShortBSDInfo)
        if info is None or info.status == 5 or info.pgid == pgid or info.uid != os.getuid():
            continue
        before = darwin_pidinfo(pid, 17, DarwinUniqueInfo)
        if before is None:
            continue
        try:
            environment = darwin_environment(pid)
        except ValueError as error:
            after = darwin_pidinfo(pid, 17, DarwinUniqueInfo)
            if (after is None or before.uniqueid != after.uniqueid
                    or before.idversion != after.idversion):
                continue  # exec/exit raced the environment read; rescan.
            raise OSError(errno.EIO, "process environment incomplete") from error
        except OSError as error:
            # Platform binaries can conceal their environment. Same-group
            # children still belong to the held-leader cleanup path.
            if error.errno in (errno.ESRCH, errno.EPERM, errno.EACCES, errno.EINVAL):
                continue
            raise
        after = darwin_pidinfo(pid, 17, DarwinUniqueInfo)
        if (after is not None and before.uniqueid == after.uniqueid
                and before.idversion == after.idversion and KEY + token in environment):
            marked[(pid, after.uniqueid)] = after.idversion
    return marked


def darwin_refresh_marked(known):
    for pid, uniqueid in list(known):
        identity = darwin_pidinfo(pid, 17, DarwinUniqueInfo)
        info = darwin_pidinfo(pid, 13, DarwinShortBSDInfo)
        if identity is None or identity.uniqueid != uniqueid or info is None or info.status == 5:
            del known[(pid, uniqueid)]
        else:
            known[(pid, uniqueid)] = identity.idversion


def darwin_signal(pid, version, signum):
    audit = (ctypes.c_uint32 * 8)()
    audit[5], audit[7] = pid, version
    libproc = ctypes.CDLL("/usr/lib/libproc.dylib", use_errno=True)
    result = libproc.proc_signal_with_audittoken(ctypes.byref(audit), signum)
    # This API returns errno itself; the kernel holds the matching process
    # identity while signalling it. An intervening exec is retried next scan.
    if result not in (0, errno.ESRCH):
        raise OSError(result, "owned process signal failed")


def child_exit_status(child):
    return os.waitid(os.P_PID, child.pid, os.WEXITED | os.WNOHANG | os.WNOWAIT)


def stop_owned_group(child, token):
    # Do not poll/wait/reap child before this function completes. Its PID
    # anchors this group even when the command has already exited.
    known = {}
    for signum in (signal.SIGTERM, signal.SIGKILL):
        deadline = time.monotonic() + 1.5
        while True:
            group = darwin_live_group(child.pid)
            darwin_refresh_marked(known)
            known.update(darwin_marked_processes(token, child.pid))
            if not group and not known:
                return True
            if group:
                try:
                    os.killpg(child.pid, signum)
                except ProcessLookupError:
                    pass
            for (pid, _), version in known.items():
                darwin_signal(pid, version, signum)
            if time.monotonic() >= deadline:
                break
            time.sleep(0.02)
    darwin_refresh_marked(known)
    known.update(darwin_marked_processes(token, child.pid))
    if not darwin_live_group(child.pid) and not known:
        return True
    return False


def limit_file_size():
    # A backend writes its output into files (Wolfram buffers stdout in a
    # stream file). Bound every file it writes, so that a runaway backend is
    # stopped by SIGXFSZ instead of filling the volume.
    stat = os.statvfs(".")
    limit = min(FILE_SIZE_LIMIT, stat.f_bavail * stat.f_frsize // 4)
    resource.setrlimit(resource.RLIMIT_FSIZE, (limit, limit))


def start_reaper(child, token):
    # The supervisor can itself be killed. A forked reaper then sees its
    # parent change and stops the backend group, which would otherwise run on
    # with no owner.
    supervisor = os.getpid()
    reaper = os.fork()
    if reaper:
        return reaper
    try:
        devnull = os.open(os.devnull, os.O_RDWR)
        for descriptor in (0, 1, 2):
            os.dup2(devnull, descriptor)
        signal.signal(signal.SIGTERM, signal.SIG_DFL)
        signal.signal(signal.SIGINT, signal.SIG_IGN)
        while os.getppid() == supervisor:
            time.sleep(0.2)
        stop_owned_group(child, token.encode("ascii"))
    finally:
        os._exit(0)


def supervise(command, status_path, token):
    child = None
    reaper = None
    complete = False
    result = {"CleanupComplete": False}
    cancelled = False

    def cancel(_signum, _frame):
        nonlocal cancelled
        cancelled = True

    signal.signal(signal.SIGTERM, cancel)
    signal.signal(signal.SIGINT, cancel)
    try:
        # Inherited output pipes carry backend bytes directly to Wolfram.
        # The supervisor never blocks on forwarding output and can always
        # receive cancellation, even when a backend filled an output pipe.
        child = subprocess.Popen(command, stdin=subprocess.DEVNULL, start_new_session=True,
                                 env={**os.environ, "EFTRIX_EXECUTION_TOKEN": token},
                                 preexec_fn=limit_file_size)
        reaper = start_reaper(child, token)
        while child_exit_status(child) is None and not cancelled:
            if select.select([sys.stdin.buffer], [], [], 0.02)[0]:
                os.read(sys.stdin.fileno(), 4096)  # Any control input or EOF cancels.
                cancelled = True
        complete = stop_owned_group(child, token.encode("ascii"))
        if complete:
            result = {"BackendExitCode": child.wait(), "CleanupComplete": True}
    except (OSError, ValueError) as error:
        result["Error"] = str(error)
    finally:
        if child is None:
            complete = True
            result["CleanupComplete"] = True
        if child is not None and not complete:
            try:
                complete = stop_owned_group(child, token.encode("ascii"))
                if complete:
                    result = {"BackendExitCode": child.wait(), "CleanupComplete": True,
                              **({"Error": result["Error"]} if "Error" in result else {})}
            except OSError as error:
                result["Error"] = str(error)
        if reaper is not None:
            os.kill(reaper, signal.SIGKILL)
            os.waitpid(reaper, 0)
        temporary = status_path + ".tmp"
        with open(temporary, "w", encoding="utf-8") as stream:
            json.dump(result, stream)
        os.replace(temporary, status_path)
    return 0 if complete and "Error" not in result else 2


def darwin_probe():
    if not hasattr(os, "waitid") or not hasattr(os, "WNOWAIT"):
        raise OSError("unreaped child status unavailable")
    darwin_live_group(os.getpgrp())
    darwin_pidinfo(os.getpid(), 17, DarwinUniqueInfo)
    darwin_environment(os.getpid())
    ctypes.CDLL("/usr/lib/libproc.dylib").proc_signal_with_audittoken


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
        except (AttributeError, OSError, TypeError, ValueError):
            return 2
    if len(sys.argv) >= 4 and sys.argv[1] == "--limited" and sys.argv[2] == "--":
        limit_file_size()
        os.execvp(sys.argv[3], sys.argv[3:])
    if darwin and len(sys.argv) >= 6 and sys.argv[1] == "--supervise" and sys.argv[4] == "--":
        return supervise(sys.argv[5:], sys.argv[2], sys.argv[3])
    if len(sys.argv) != 2 or not sys.argv[1]:
        return 2
    token = sys.argv[1].encode("ascii")
    if darwin:
        return 2
    return 0 if stop_marked(token) else 1


if __name__ == "__main__":
    sys.exit(main())
