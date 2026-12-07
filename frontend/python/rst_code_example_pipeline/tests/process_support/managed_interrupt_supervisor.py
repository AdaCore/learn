"""Observe managed-context interruption before independently reaping its tree."""

import json
import os
from pathlib import Path
import signal
import sys
import time

# Importing this worker installs its Linux subreaper in this disposable process.
from process_tree_supervisor import interrupted, kill_private_group, reap_child
from tests.process_supervisor import managed_process, start_process

READY_STATE_NAME = "ready.json"
OBSERVATION_NAME = "cleanup-observation.json"


def ready_child(directory, process, unrelated):
    ready = directory / READY_STATE_NAME
    deadline = time.monotonic() + 5

    while not ready.exists():
        assert process.poll() is None, "fixture root exited before readiness"
        assert time.monotonic() < deadline, "fixture root did not become ready"
        time.sleep(0.01)

    state = json.loads(ready.read_text())
    child = state["child"]
    assert state["group"] == process.pid == os.getpgid(child) != os.getpgrp()
    assert os.getpgid(unrelated.pid) == unrelated.pid != process.pid
    return child


def independent_cleanup(process, unrelated, child, child_reaped):
    if child is not None and not child_reaped:
        assert process is not None
        assert os.getpgid(child) == process.pid != os.getpgrp()

    for owned in (process, unrelated):
        if owned is None:
            continue

        kill_private_group(owned)
        owned.wait(timeout=5)

        for stream in (owned.stdout, owned.stderr):
            if stream is not None:
                stream.close()

    if child is not None and not child_reaped:
        assert reap_child(child, 5) is not None
        child_reaped = True

    return child_reaped


def observe(directory):
    signal.signal(signal.SIGTERM, interrupted)
    parent = Path(__file__).with_name("supervisor_parent.py")
    unrelated = start_process(
        [sys.executable, str(Path(__file__).with_name("supervisor_idle.py"))]
    )
    primary = KeyboardInterrupt("managed process interrupted")
    report: dict[str, object] = {"supervisor": os.getpid()}
    process = None
    child = None
    child_reaped = False

    try:
        try:
            with managed_process(
                [sys.executable, "-u", str(parent), str(directory), "resistant"]
            ) as process:
                child = ready_child(directory, process, unrelated)
                raise primary
        except KeyboardInterrupt as error:
            report["original_interrupt_preserved"] = error is primary
        else:
            raise AssertionError("managed context swallowed KeyboardInterrupt")

        assert process is not None
        report["root_reaped_before_fallback"] = process.poll() is not None
        report["root_returncode"] = process.returncode

        try:
            status = reap_child(child, 0.5)
        except ChildProcessError:
            # A leaked live leader still owns its child; this observer cannot
            # reap that child until the independent fallback kills the leader.
            status = None

        child_reaped = status is not None
        report["child_reaped_before_fallback"] = child_reaped
        report["child_exit_signal"] = (
            os.WTERMSIG(status)
            if status is not None and os.WIFSIGNALED(status)
            else None
        )
        report["unrelated_alive"] = unrelated.poll() is None
    finally:
        # These signals run after the observations and use no cleanup operation
        # from the managed context under test.
        report["independent_cleanup_complete"] = independent_cleanup(
            process, unrelated, child, child_reaped
        )
        (directory / OBSERVATION_NAME).write_text(json.dumps(report))


if __name__ == "__main__":
    assert sys.argv[2] == "interrupted-context"
    observe(Path(sys.argv[1]))
