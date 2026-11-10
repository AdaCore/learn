"""Isolate orphan adoption and independently clean up a supervised process tree."""

import ctypes
import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import time

sys.path.insert(0, str(Path(__file__).resolve().parents[2]))

from tests.process_supervisor import finish, start_process, stop_process

PR_SET_CHILD_SUBREAPER = 36
assert ctypes.CDLL(None).prctl(PR_SET_CHILD_SUBREAPER, 1, 0, 0, 0) == 0


def interrupted(signum, frame):
    raise RuntimeError("supervisor interrupted")


def reap_child(pid, timeout):
    deadline = time.monotonic() + timeout

    while time.monotonic() < deadline:
        waited, status = os.waitpid(pid, os.WNOHANG)

        if waited:
            return status

        time.sleep(0.01)

    return None


def kill_private_group(process):
    assert process.pid != os.getpgrp()

    try:
        os.killpg(process.pid, signal.SIGKILL)
    except ProcessLookupError:
        pass


def decoded(value):
    return value.decode() if isinstance(value, bytes) else value


def observe(directory, mode):
    signal.signal(signal.SIGTERM, interrupted)
    worker = Path(__file__).with_name("supervisor_parent.py")
    process = start_process([sys.executable, "-u", str(worker), str(directory), mode])
    unrelated = start_process(
        [sys.executable, str(Path(__file__).with_name("supervisor_idle.py"))]
    )
    report = {"supervisor": os.getpid(), "mode": mode}
    child = None
    child_reaped = False
    verified = False

    try:
        ready = directory / "ready.json"
        deadline = time.monotonic() + 5

        while not ready.exists():
            assert process.poll() is None, "fixture root exited before readiness"
            assert time.monotonic() < deadline, "fixture root did not become ready"
            time.sleep(0.01)

        state = json.loads(ready.read_text())
        child = state["child"]
        assert state["group"] == process.pid == os.getpgid(child) != os.getpgrp()
        assert os.getpgid(unrelated.pid) == unrelated.pid != process.pid
        verified = True
        heartbeat = directory / "heartbeat"
        report["heartbeat_at_readiness"] = heartbeat.read_text().count("\n")

        if mode == "exited-leader":
            assert process.wait(timeout=5) == 0
            report["leader_exited_before_cleanup"] = True
            stop_process(process)
        else:
            try:
                finish(process, expected=0, timeout=0.2)
            except subprocess.TimeoutExpired as error:
                report["primary_timeout"] = error.timeout
                report["captured_stdout"] = decoded(error.stdout)
                report["captured_stderr"] = decoded(error.stderr)
            else:
                raise AssertionError("timeout was swallowed")

        report["root_returncode"] = process.returncode

        if mode in ("graceful", "escalate"):
            assert (directory / "reaped").read_text() == str(child)
            child_reaped = True

            try:
                os.kill(child, 0)
            except ProcessLookupError:
                report["child_absent"] = True
            else:
                report["child_absent"] = False
        else:
            status = reap_child(child, 0.5)
            child_reaped = status is not None
            report["child_exit_signal"] = (
                os.WTERMSIG(status)
                if status is not None and os.WIFSIGNALED(status)
                else None
            )

        report["child_reaped_before_fallback"] = child_reaped
        report["heartbeat_before"] = heartbeat.read_text().count("\n")
        report["unrelated_alive"] = unrelated.poll() is None
        report["heartbeat_after"] = heartbeat.read_text().count("\n")
    finally:
        # This fallback uses its own signals and waitpid rather than the helper
        # under test, so a deliberately broken cleanup remains disposable.
        if child is not None and not child_reaped:
            assert verified
            assert os.getpgid(child) == process.pid != os.getpgrp()
            kill_private_group(process)
            assert reap_child(child, 5) is not None
            child_reaped = True

        for owned in (process, unrelated):
            kill_private_group(owned)
            owned.wait(timeout=5)

            for stream in (owned.stdout, owned.stderr):
                if stream is not None:
                    stream.close()

        report["independent_cleanup_complete"] = child_reaped
        (directory / "cleanup-observation.json").write_text(json.dumps(report))


if __name__ == "__main__":
    observe(Path(sys.argv[1]), sys.argv[2])
