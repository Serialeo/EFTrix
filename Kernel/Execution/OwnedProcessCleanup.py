"""Stop processes carrying one EFTrix execution workspace's environment token.

This is a runtime resource helper, not a scientific result or a saved job state.
Linux pidfds keep signals tied to the process inspected even if a PID is reused.
"""

import os
import select
import signal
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


def main():
    if sys.argv[1:] == ["--probe"]:
        try:
            descriptor = os.pidfd_open(os.getpid())
            signal.pidfd_send_signal(descriptor, 0)
            os.close(descriptor)
            return 0
        except (AttributeError, OSError):
            return 2
    if len(sys.argv) != 2 or not sys.argv[1]:
        return 2
    token = sys.argv[1].encode("ascii")
    return 0 if stop_marked(token) else 1


if __name__ == "__main__":
    sys.exit(main())
