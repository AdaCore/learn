"""Checker timeouts preserve diagnostics and reap only their owned descendants."""

import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import time
from types import SimpleNamespace

import pytest

from . import process_supervisor as supervisor

WORKERS = Path(__file__).parent / "process_support"


# ---------------------------------------------------------------------------
# Supervisor completion and timeout behavior
# ---------------------------------------------------------------------------

def test_default_checker_wait_remains_45_seconds():
    seen = []
    process = SimpleNamespace(
        returncode=0,
        communicate=lambda *, timeout: seen.append(timeout) or ("", ""),
    )

    assert supervisor.finish(process, expected=0) == ("", "")
    assert seen == [45]


def test_timeout_remains_primary_when_cleanup_fails(monkeypatch):
    timeout = subprocess.TimeoutExpired(
        ["fixture command"], 45, output="partial output"
    )
    cleanup = RuntimeError("cleanup failed")

    def communicate(**kwargs):
        raise timeout

    def fail_cleanup(process):
        raise cleanup

    monkeypatch.setattr(supervisor, "stop_process", fail_cleanup)

    with pytest.raises(subprocess.TimeoutExpired) as caught:
        supervisor.finish(SimpleNamespace(communicate=communicate), expected=0)

    assert caught.value is timeout
    assert caught.value.__cause__ is cleanup
    assert caught.value.output == "partial output"


@pytest.mark.parametrize("returncode", [0, 7], ids=["success", "failure"])
def test_normal_completion_captures_stdout_stderr_and_requested_status(returncode):
    with supervisor.managed_process(
        [sys.executable, str(WORKERS / "supervisor_echo.py"), str(returncode)]
    ) as process:
        stdout, stderr = supervisor.finish(process, expected=returncode)

    assert stdout == "observed standard output\n"
    assert stderr == "observed standard error\n"


# ---------------------------------------------------------------------------
# Registering and managing owned process groups
# ---------------------------------------------------------------------------

def test_unregistered_group_is_rejected_before_any_signal(monkeypatch):
    signalled = []
    monkeypatch.setattr(os, "killpg", lambda *args: signalled.append(args))

    with pytest.raises(ValueError, match="registered"):
        supervisor.stop_process(SimpleNamespace(pid=os.getpid()))

    assert signalled == []


def test_managed_context_preserves_primary_failure_when_cleanup_fails(monkeypatch):
    primary = subprocess.TimeoutExpired(["fixture command"], 45)
    cleanup = RuntimeError("context cleanup failed")

    def fail_cleanup(process):
        raise cleanup

    with pytest.raises(subprocess.TimeoutExpired) as caught:
        with supervisor.managed_process(
            [sys.executable, str(WORKERS / "supervisor_echo.py"), "0"]
        ) as process:
            supervisor.finish(process, expected=0)
            monkeypatch.setattr(supervisor, "stop_process", fail_cleanup)
            raise primary

    assert caught.value is primary
    assert caught.value.__cause__ is cleanup


@pytest.mark.skipif(
    not hasattr(os, "WNOWAIT"), reason="non-reaping exit observation is required"
)
def test_registration_accepts_a_quick_exited_child_before_it_is_reaped():
    process = subprocess.Popen(
        [sys.executable, str(WORKERS / "supervisor_echo.py"), "0"],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        start_new_session=True,
    )

    try:
        deadline = time.monotonic() + 5

        while (
            os.waitid(os.P_PID, process.pid, os.WEXITED | os.WNOWAIT | os.WNOHANG)
            is None
        ):
            assert time.monotonic() < deadline, "fixture child did not exit"
            time.sleep(0.01)

        supervisor.register_process(process)

        stdout, stderr = supervisor.finish(process, expected=0)

        assert stdout == "observed standard output\n"
        assert stderr == "observed standard error\n"
    finally:
        try:
            os.killpg(process.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass

        process.communicate(timeout=5)


# ---------------------------------------------------------------------------
# Parallel checker deadlines
# ---------------------------------------------------------------------------

@pytest.mark.parametrize("requested, expected_timeout", [(None, 45), (180, 180)])
def test_parallel_finish_forwards_default_and_explicit_deadlines(
    monkeypatch, requested, expected_timeout
):
    from . import parallel_helpers

    seen = []
    process = object()

    def finish(actual, expected, *, timeout):
        seen.append((actual, expected, timeout))
        return "stdout", "stderr"

    monkeypatch.setattr(supervisor, "finish", finish)
    options = {} if requested is None else {"timeout": requested}

    result = parallel_helpers._finish(process, 7, **options)

    assert result == ("stdout", "stderr")
    assert seen == [(process, 7, expected_timeout)]


@pytest.mark.toolchain
def test_actual_parallel_checker_timeout_stops_its_registered_group(tmp_path):
    from .parallel_helpers import (
        _controlled_configuration,
        _corpus,
        _finish,
        _start_check,
        _wait_state,
    )

    _, build = _corpus(tmp_path / "corpus")
    config, state, release = _controlled_configuration(tmp_path, wait=True)

    with _start_check(build, config, 2) as process:
        _wait_state(state, lambda value: len(value["entries"]) >= 2, process)

        try:
            with pytest.raises(subprocess.TimeoutExpired) as caught:
                _finish(process, expected=0, timeout=0.2)

            assert caught.value.timeout == 0.2
            assert process.returncode is not None
            assert process.returncode < 0
        finally:
            release.touch()


# ---------------------------------------------------------------------------
# Stopping and reaping owned process groups
# ---------------------------------------------------------------------------

def run_tree_observer(
    directory, mode, *, worker=WORKERS / "process_tree_supervisor.py"
):
    """Let the disposable subreaper run its independent fallback on interruption."""
    process = subprocess.Popen(
        [
            sys.executable,
            str(worker),
            str(directory),
            mode,
        ],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        start_new_session=True,
    )

    try:
        stdout, stderr = process.communicate(timeout=25)
        assert process.returncode == 0, stdout + stderr
    finally:
        if process.poll() is None:
            os.killpg(process.pid, signal.SIGTERM)

            try:
                process.communicate(timeout=10)
            except subprocess.TimeoutExpired:
                os.killpg(process.pid, signal.SIGKILL)
                process.communicate(timeout=5)

        for stream in (process.stdout, process.stderr):
            if stream is not None:
                stream.close()

    return json.loads((directory / "cleanup-observation.json").read_text())


@pytest.mark.skipif(
    sys.platform != "linux", reason="orphan adoption uses Linux subreapers"
)
@pytest.mark.parametrize(
    "mode, root_status",
    [("graceful", 0), ("escalate", -signal.SIGKILL)],
)
def test_timeout_reaps_group_without_signalling_unrelated_processes(
    tmp_path, mode, root_status
):
    observed = run_tree_observer(tmp_path, mode)

    assert observed["supervisor"] != os.getpid()
    assert observed["primary_timeout"] == 0.2
    assert observed["root_returncode"] == root_status
    assert observed["child_absent"] is True
    assert observed["child_reaped_before_fallback"] is True
    assert observed["unrelated_alive"] is True
    assert observed["independent_cleanup_complete"] is True
    assert "parent standard output" in observed["captured_stdout"]
    assert "parent standard error" in observed["captured_stderr"]


@pytest.mark.skipif(
    sys.platform != "linux", reason="orphan adoption uses Linux subreapers"
)
@pytest.mark.parametrize("mode", ["resistant", "exited-leader"])
def test_resistant_descendant_is_killed_even_after_leader_pipes_close(tmp_path, mode):
    observed = run_tree_observer(tmp_path, mode)

    assert observed["supervisor"] != os.getpid()
    assert observed["child_reaped_before_fallback"] is True
    assert observed["child_exit_signal"] == signal.SIGKILL
    assert observed["heartbeat_at_readiness"] >= 3
    assert observed["heartbeat_after"] == observed["heartbeat_before"]
    assert observed["unrelated_alive"] is True
    assert observed["independent_cleanup_complete"] is True

    if mode == "resistant":
        assert observed["primary_timeout"] == 0.2
        assert observed["root_returncode"] == -signal.SIGTERM
    else:
        assert observed["leader_exited_before_cleanup"] is True
        assert observed["root_returncode"] == 0


@pytest.mark.skipif(
    sys.platform != "linux", reason="orphan adoption uses Linux subreapers"
)
def test_keyboard_interrupt_reaps_managed_group_before_independent_fallback(tmp_path):
    observed = run_tree_observer(
        tmp_path,
        "interrupted-context",
        worker=WORKERS / "managed_interrupt_supervisor.py",
    )

    assert observed["supervisor"] != os.getpid()
    assert observed["original_interrupt_preserved"] is True
    assert observed["root_reaped_before_fallback"] is True
    assert observed["root_returncode"] == -signal.SIGTERM
    assert observed["child_reaped_before_fallback"] is True
    assert observed["child_exit_signal"] == signal.SIGKILL
    assert observed["unrelated_alive"] is True
    assert observed["independent_cleanup_complete"] is True
