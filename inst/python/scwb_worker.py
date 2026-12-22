"""Start with python -I -S, before package imports. Restrict worker writes.

Linux Landlock ABI >= 3, x86-64 or AArch64. This is a filesystem write
boundary for cooperative scientific workers, not an untrusted code sandbox.
"""
import ctypes
import glob
import json
import stat
import os
import platform
import sys
import tempfile


def restrict(roots):
    if sys.platform != "linux" or platform.machine() not in ("x86_64", "aarch64"):
        raise RuntimeError("unsupported worker platform")
    libc = ctypes.CDLL(None, use_errno=True)
    syscall = libc.syscall

    def checked(rc):
        if rc < 0:
            raise OSError(ctypes.get_errno(), os.strerror(ctypes.get_errno()))
        return rc

    # landlock_create_ruleset, landlock_add_rule, landlock_restrict_self
    if checked(syscall(444, 0, 0, 1)) < 3:
        raise RuntimeError("Landlock ABI 3 or newer required for TRUNCATE")
    # WRITE_FILE, REMOVE_*, MAKE_*, REFER and TRUNCATE.
    rights = (1 << 1) | sum(1 << bit for bit in range(4, 15))
    attr = ctypes.c_uint64(rights)
    rules = checked(syscall(444, ctypes.byref(attr), 8, 0))
    try:
        for path in roots:
            fd = os.open(path, os.O_PATH | os.O_DIRECTORY | os.O_NOFOLLOW)
            try:
                entry = (ctypes.c_uint64 * 2)(rights, fd)
                checked(syscall(445, rules, 1, ctypes.byref(entry), 0))
            finally:
                os.close(fd)
        # The CUDA driver names new threads via /proc/self/task/<tid>/comm
        # with O_WRONLY | O_TRUNC. Future TIDs cannot be listed in advance.
        # Limit this exception to our own task tree on NVIDIA hosts.
        if os.path.exists("/dev/nvidiactl"):
            fd = os.open("/proc/self/task", os.O_PATH | os.O_DIRECTORY)
            try:
                entry = (ctypes.c_uint64 * 2)((1 << 1) | (1 << 14), fd)
                checked(syscall(445, rules, 1, ctypes.byref(entry), 0))
            finally:
                os.close(fd)
        # CUDA opens its character devices read/write. Never grant a
        # general /dev subtree (it may include unrelated mounted files).
        devices = ["/dev/null", "/dev/nvidiactl", "/dev/nvidia-uvm",
                   "/dev/nvidia-uvm-tools", *glob.glob("/dev/nvidia[0-9]*")]
        for path in devices:
            if not os.path.exists(path) or not stat.S_ISCHR(os.lstat(path).st_mode):
                continue
            fd = os.open(path, os.O_PATH | os.O_NOFOLLOW)
            try:
                entry = (ctypes.c_uint64 * 2)(1 << 1, fd)
                checked(syscall(445, rules, 1, ctypes.byref(entry), 0))
            finally:
                os.close(fd)
        checked(libc.prctl(38, 1, 0, 0, 0))  # PR_SET_NO_NEW_PRIVS
        checked(syscall(446, rules, 0))
    finally:
        os.close(rules)


if __name__ == "__main__":
    split = sys.argv.index("--")
    roots = sys.argv[1:split]
    # Both roots come from the parent, never from scientific request fields.
    try:
        scratch = tempfile.mkdtemp(dir=roots[0])
        restrict(roots)
        target = sys.argv[split + 1:]
        os.environ.pop("SCWB_WORKER_MODEL", None)
        if target[0] == "--bound-model":
            target = target[1:]
            # Consume only the binding line. Further bytes on stdin belong
            # to the worker's matrix stream and must survive exec.
            line = bytearray()
            while True:
                byte = os.read(0, 1)
                if byte == b"\n":
                    break
                if not byte or len(line) > 32768:
                    raise RuntimeError("invalid model binding")
                line += byte
            model = json.loads(line)
            if not os.path.isdir(model) or os.path.realpath(model) != model:
                raise RuntimeError("invalid model owner")
            os.environ["SCWB_WORKER_MODEL"] = model
        os.chdir(scratch)
        for key in ("TMPDIR", "TMP", "TEMP", "HOME", "XDG_CACHE_HOME",
                    "MPLCONFIGDIR", "NUMBA_CACHE_DIR", "CUDA_CACHE_PATH"):
            os.environ[key] = scratch
        for fd in os.listdir("/proc/self/fd"):
            if int(fd) > 2:
                try:
                    os.close(int(fd))
                except OSError:
                    pass
    except Exception as exc:
        sys.exit(f"PYBENCH_WRITE_ISOLATION_UNAVAILABLE: {exc}")
    os.execv(sys.executable, [sys.executable, "-B", *target])
