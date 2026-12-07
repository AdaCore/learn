"""File and process helpers for the external pipeline consumers."""

import os
from pathlib import Path
import signal
import shutil
import subprocess
import sys

FIXTURES = Path(__file__).parent / "fixtures"
PROCESS_TIMEOUT = 120
CLEANUP_TIMEOUT = 5
WRAPPER = Path(__file__).resolve().parents[2] / "tests" / "compile_blocks.py"


def copy_fixture(name, destination, group="occurrences"):
    """Copy a readable source fixture into an isolated test workspace."""
    shutil.copyfile(FIXTURES / group / name, destination)
    return destination


def sphinx_environment(build, *extra_paths):
    """Let child processes import the checkout's extensions from fixture directories."""
    paths = [str(path) for path in extra_paths]
    paths.append(str(Path(__file__).resolve().parents[1]))
    paths.extend(
        str(Path(entry).resolve())
        for entry in os.environ.get("PYTHONPATH", "").split(os.pathsep)
        if entry
    )
    return dict(os.environ, SRC_TEST_DIR=str(build), PYTHONPATH=os.pathsep.join(paths))


def run_command(command, timeout=PROCESS_TIMEOUT, **kwargs):
    """Bound execution and clean up the process group owned by this command."""
    process = subprocess.Popen(
        command,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        start_new_session=True,
        **kwargs,
    )

    try:
        stdout, stderr = process.communicate(timeout=timeout)
    except BaseException:
        try:
            os.killpg(process.pid, signal.SIGTERM)
        except ProcessLookupError:
            pass

        try:
            process.communicate(timeout=CLEANUP_TIMEOUT)
        except subprocess.TimeoutExpired:
            pass
        finally:
            # A descendant may close its pipes and outlive the group leader.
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

    return subprocess.CompletedProcess(command, process.returncode, stdout, stderr)


def run_wrapper(build, *arguments):
    return run_command(
        [
            sys.executable,
            str(WRAPPER),
            "--keep_files",
            "--build-dir",
            str(build),
            *map(str, arguments),
        ]
    )


def file_snapshot(root):
    return {path: path.read_bytes() for path in root.rglob("*") if path.is_file()}
