#!/usr/bin/env python3
"""Record disk headroom and terminate only the candidate command on a breach."""

import json
import os
from pathlib import Path
import shutil
import signal
import subprocess
import sys
import time

GIB = 1024**3
record, scratch, docker_storage, *command = sys.argv[1:]
keep_tty = command[0] == "--keep-tty"
if keep_tty:
    command.pop(0)
record = Path(record)
paths = (scratch, docker_storage, str(record.parent))
minimum = {path: shutil.disk_usage(path).free for path in paths}
started = time.monotonic()
received = None


def request_stop(signum, _frame):
    global received
    received = signal.Signals(signum).name


signal.signal(signal.SIGTERM, request_stop)
signal.signal(signal.SIGINT, request_stop)
if min(minimum.values()) < 34 * GIB:
    raise SystemExit(f"Preflight requires 34 GiB free on every build filesystem: {minimum}")

# Keep the sudo ticket's controlling terminal for local builds, but retain
# a separate process group so the guard can stop only its own child.
isolation = {"preexec_fn": os.setpgrp} if keep_tty else {"start_new_session": True}
child = subprocess.Popen(command, **isolation)
breach = None


def save(status):
    temporary = record.with_suffix(".tmp")
    temporary.write_text(json.dumps({
        "status": status, "owned_child_pid": child.pid,
        "seconds": round(time.monotonic() - started, 2),
        "minimum_disk_free_bytes": minimum, "child_exit": child.poll(),
        "stop_reason": breach, "disk_floor_bytes": 10 * GIB,
    }, indent=2) + "\n")
    temporary.replace(record)


def stop_child():
    try:
        os.killpg(child.pid, signal.SIGTERM)
        child.wait(timeout=15)
    except ProcessLookupError:
        pass
    except subprocess.TimeoutExpired:
        os.killpg(child.pid, signal.SIGKILL)
    child.wait()


try:
    while True:
        for path in paths:
            minimum[path] = min(minimum[path], shutil.disk_usage(path).free)
        if received or min(minimum.values()) < 10 * GIB:
            breach = received or "disk floor"
            stop_child()
            break
        if child.poll() is not None:
            break
        save("running")
        time.sleep(2)
finally:
    if child.poll() is None:
        stop_child()
    passed = not breach and child.returncode == 0
    save("passed" if passed else "failed")
sys.exit(0 if passed else 1)
