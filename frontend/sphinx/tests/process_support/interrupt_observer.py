"""Observe interrupted command cleanup before applying independent fallback."""

import ctypes
import os
from pathlib import Path
import signal
import subprocess
import sys
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))

import pipeline_support
from interrupt_support import (
    CHILD_READY_FILE,
    CLEANUP_TIMEOUT,
    REAP_OBSERVATION_TIMEOUT,
    RESULT_FILE,
    TREE_FILE,
    UNRELATED_READY_FILE,
    WORKERS,
    kill_owned_group,
    publish,
    ready,
    reap_child,
)

PR_SET_CHILD_SUBREAPER = 36


def interrupted_observer(signum, frame):
    raise RuntimeError("The outer watchdog interrupted the cleanup observer")


def independent_cleanup(owned, unrelated, child_pid, child_status, directory):
    """Reap only the observer's sessions after recording the tested outcome."""
    try:
        if owned is not None:
            kill_owned_group(owned)

            if child_pid is None and (directory / CHILD_READY_FILE).exists():
                child_pid = ready(directory / CHILD_READY_FILE)["pid"]

            if child_pid is not None and child_status is None:
                child_status = reap_child(child_pid, CLEANUP_TIMEOUT)

                if child_status is None:
                    raise TimeoutError(
                        "Independent fallback did not reap the owned child"
                    )
    finally:
        try:
            kill_owned_group(unrelated)
        finally:
            if owned is not None:
                for stream in (owned.stdout, owned.stderr):
                    if stream is not None:
                        stream.close()


def observe(directory):
    libc = ctypes.CDLL(None, use_errno=True)

    if libc.prctl(PR_SET_CHILD_SUBREAPER, 1, 0, 0, 0) != 0:
        raise OSError(ctypes.get_errno(), "Cannot adopt the owned descendant")

    signal.signal(signal.SIGTERM, interrupted_observer)
    unrelated = subprocess.Popen(
        [
            sys.executable,
            str(WORKERS / "interrupt_child.py"),
            str(directory / UNRELATED_READY_FILE),
        ],
        start_new_session=True,
    )
    owned = None
    child_pid = None
    child_status = None
    observation = {}
    primary = KeyboardInterrupt("interrupt the ready command")
    communicate = subprocess.Popen.communicate

    def interrupt_once(process, *args, **kwargs):
        nonlocal owned, child_pid

        if owned is None:
            owned = process
            tree = ready(directory / TREE_FILE)
            child = ready(directory / CHILD_READY_FILE)
            child_pid = child["pid"]

            observation["owned_group_verified"] = (
                tree["leader"] == process.pid
                and tree["child"] == child_pid
                and tree["group"] == process.pid
                and child["group"] == process.pid
                and os.getpgid(child_pid) == process.pid
                and process.pid not in (os.getpgrp(), unrelated.pid)
            )
            raise primary

        return communicate(process, *args, **kwargs)

    try:
        ready(directory / UNRELATED_READY_FILE)

        with patch.object(subprocess.Popen, "communicate", interrupt_once):
            try:
                pipeline_support.run_command(
                    [
                        sys.executable,
                        str(WORKERS / "interrupt_parent.py"),
                        str(directory),
                    ],
                    timeout=1,
                )
            except KeyboardInterrupt as caught:
                observation["original_interrupt_preserved"] = caught is primary
                observation["interrupt_type"] = type(caught).__name__

        assert owned is not None
        assert child_pid is not None

        observation["leader_reaped_before_fallback"] = owned.poll() is not None
        child_status = reap_child(child_pid, REAP_OBSERVATION_TIMEOUT)
        observation["child_reaped_before_fallback"] = child_status is not None
        observation["child_exit_signal"] = (
            os.WTERMSIG(child_status)
            if child_status is not None and os.WIFSIGNALED(child_status)
            else None
        )
        observation["unrelated_alive"] = unrelated.poll() is None
    finally:
        # These observations precede cleanup: fallback cannot make them pass.
        independent_cleanup(owned, unrelated, child_pid, child_status, directory)

        observation["fallback_complete"] = True
        publish(directory / RESULT_FILE, observation)


if __name__ == "__main__":
    observe(Path(sys.argv[1]))
