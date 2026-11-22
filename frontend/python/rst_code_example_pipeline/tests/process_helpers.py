"""Bound test commands and clean up the process group created for each one."""

import os
import signal
import subprocess

COMMAND_TIMEOUT = 120
CLEANUP_TIMEOUT = 5


def run_process(arguments, *, cwd=None, env=None, timeout=COMMAND_TIMEOUT):
    process = subprocess.Popen(
        arguments,
        cwd=cwd,
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        start_new_session=True,
    )

    try:
        stdout, stderr = process.communicate(timeout=timeout)
    except BaseException:
        try:
            os.killpg(process.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass

        try:
            process.communicate(timeout=CLEANUP_TIMEOUT)
        except subprocess.TimeoutExpired:
            for stream in (process.stdout, process.stderr):
                if stream is not None:
                    stream.close()
            process.wait(timeout=CLEANUP_TIMEOUT)

        raise

    return subprocess.CompletedProcess(arguments, process.returncode, stdout, stderr)
