"""Stop private checker process groups while preserving their primary failure."""

from contextlib import contextmanager
import os
import signal
import subprocess
from weakref import WeakKeyDictionary

CHECK_TIMEOUT = 45
TERM_TIMEOUT = 5
KILL_TIMEOUT = 10
_owned_groups = WeakKeyDictionary()


def register_process(process):
    """Record a newly started child whose caller created a private session."""
    group = os.getpgid(process.pid)
    if group != process.pid or group == os.getpgrp():
        raise ValueError("checker process must own a separate process group")

    _owned_groups[process] = group
    return process


def start_process(arguments, *, cwd=None, env=None):
    process = subprocess.Popen(
        arguments,
        cwd=cwd,
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        start_new_session=True,
    )
    return register_process(process)


def owned_group(process):
    try:
        group = _owned_groups.get(process)
    except TypeError:
        group = None

    if type(group) is not int or group != process.pid or group == os.getpgrp():
        raise ValueError("process group was not registered as owned by this test")

    return group


def _signal_group(group, requested):
    try:
        os.killpg(group, requested)
    except ProcessLookupError:
        pass


def stop_process(process):
    """Reap a private group even when its leader already closed both pipes."""
    group = owned_group(process)
    _signal_group(group, signal.SIGTERM)

    try:
        process.communicate(timeout=TERM_TIMEOUT)
    except subprocess.TimeoutExpired:
        pass
    finally:
        # Closed leader pipes do not establish that its descendants have exited.
        _signal_group(group, signal.SIGKILL)

        try:
            process.communicate(timeout=KILL_TIMEOUT)
        except subprocess.TimeoutExpired:
            # A process outside this group may still hold an inherited stream.
            # Close our readers rather than signal a group the test does not own.
            for stream in (process.stdout, process.stderr):
                if stream is not None:
                    stream.close()

            process.wait(timeout=KILL_TIMEOUT)
            raise


def finish(process, expected, *, timeout: float = CHECK_TIMEOUT):
    try:
        stdout, stderr = process.communicate(timeout=timeout)
    except subprocess.TimeoutExpired as timeout_error:
        try:
            stop_process(process)
        except Exception as cleanup_error:
            raise timeout_error from cleanup_error

        raise

    assert process.returncode == expected, stdout + stderr
    assert "Traceback" not in stdout + stderr
    return stdout, stderr


@contextmanager
def managed_process(arguments, *, cwd=None, env=None):
    process = start_process(arguments, cwd=cwd, env=env)

    try:
        try:
            yield process
        except BaseException as primary:
            try:
                stop_process(process)
            except Exception as cleanup_error:
                raise primary from cleanup_error

            raise
        else:
            stop_process(process)
    finally:
        for stream in (process.stdout, process.stderr):
            if stream is not None:
                stream.close()
