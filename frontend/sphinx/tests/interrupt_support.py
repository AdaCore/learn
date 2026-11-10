"""Bounded, owned-process observations for the Sphinx command helper tests."""

import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import time

WORKERS = Path(__file__).parent / "process_support"
TREE_FILE = "owned-tree.json"
CHILD_READY_FILE = "owned-child-ready.json"
UNRELATED_READY_FILE = "unrelated-ready.json"
RESULT_FILE = "interrupt-result.json"
READY_TIMEOUT = 5
ACTOR_TIMEOUT = 60
REAP_OBSERVATION_TIMEOUT = 0.5
CLEANUP_TIMEOUT = 5
POLL_INTERVAL = 0.01


def publish(path, value):
    temporary = path.with_suffix(".pending")
    temporary.write_text(json.dumps(value))
    temporary.replace(path)


def ready(path):
    deadline = time.monotonic() + READY_TIMEOUT

    while not path.exists():
        if time.monotonic() >= deadline:
            raise TimeoutError(f"Process did not publish readiness: {path}")

        time.sleep(POLL_INTERVAL)

    return json.loads(path.read_text())


def reap_child(pid, timeout):
    """Observe adoption and reaping without sending any signal."""
    deadline = time.monotonic() + timeout

    while time.monotonic() < deadline:
        try:
            reaped, status = os.waitpid(pid, os.WNOHANG)
        except ChildProcessError:
            # A still-live group leader may not have relinquished its child.
            reaped = 0
        else:
            if reaped == pid:
                return status

        time.sleep(POLL_INTERVAL)

    return None


def kill_owned_group(process):
    """Every caller created this process with start_new_session=True."""
    try:
        os.killpg(process.pid, signal.SIGKILL)
    except ProcessLookupError:
        pass

    process.wait(timeout=CLEANUP_TIMEOUT)


def run_observer(directory):
    command = [
        sys.executable,
        str(WORKERS / "interrupt_observer.py"),
        str(directory),
    ]
    process = subprocess.Popen(
        command,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        start_new_session=True,
    )

    try:
        stdout, stderr = process.communicate(timeout=25)
    except BaseException:
        # Let the observer's finally block reap its separately owned sessions.
        try:
            os.killpg(process.pid, signal.SIGTERM)
        except ProcessLookupError:
            pass

        try:
            process.communicate(timeout=10)
        except subprocess.TimeoutExpired:
            pass
        finally:
            kill_owned_group(process)

        raise
    finally:
        for stream in (process.stdout, process.stderr):
            if stream is not None:
                stream.close()

    return subprocess.CompletedProcess(command, process.returncode, stdout, stderr)
