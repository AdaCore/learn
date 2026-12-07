"""Bound catalog process barriers and clean up only test-owned process groups."""

from contextlib import contextmanager
from dataclasses import dataclass
import json
import os
from pathlib import Path
import select
import signal
import shutil
import subprocess
import sys
import time
from weakref import WeakKeyDictionary

from .process_helpers import CLEANUP_TIMEOUT, run_process
from .identity_helpers import FIXTURES as SOURCE_FIXTURES, section
from .toolchain_fixtures import configured_tool_environment
from rst_code_example_pipeline import toolchain_info

WORKERS = Path(__file__).parent / "process_support"
FIXTURES = Path(__file__).parent / "fixtures" / "catalog_process"
LESSON_NAME = "lesson.rst"
OTHER_SOURCE_NAME = "other.rst"
BUILD_NAME = "build"
RUN_LOG_NAME = "run.log"
BARRIER_TIMEOUT = 20
_event_buffers = WeakKeyDictionary()


def run(arguments, *, cwd=None, env=None):
    return run_process(list(map(str, arguments)), cwd=cwd, env=env)


@contextmanager
def child(worker, *arguments, cwd=None, env=None, pass_fds=()):
    process = subprocess.Popen(
        [sys.executable, "-u", str(worker), *map(str, arguments)],
        cwd=cwd,
        env=env,
        pass_fds=pass_fds,
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        bufsize=1,
        start_new_session=True,
    )

    try:
        yield process
    finally:
        try:
            os.killpg(process.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass

        process.wait(timeout=CLEANUP_TIMEOUT)

        for stream in (process.stdin, process.stdout, process.stderr):
            if stream is not None:
                stream.close()


def event(process, timeout=BARRIER_TIMEOUT):
    """Read one complete JSON event without an unbounded partial-line read."""
    assert process.stdout is not None
    pending = _event_buffers.setdefault(process, bytearray())
    deadline = time.monotonic() + timeout

    while b"\n" not in pending:
        remaining = deadline - time.monotonic()
        assert remaining > 0, "child did not reach the expected barrier"
        ready, _, _ = select.select([process.stdout], [], [], remaining)
        assert ready, "child did not reach the expected barrier"
        chunk = os.read(process.stdout.fileno(), 4096)
        assert chunk, "child exited before the expected barrier"
        pending.extend(chunk)

    line, _, tail = pending.partition(b"\n")
    _event_buffers[process] = bytearray(tail)
    return json.loads(line)


def release(process, value="save"):
    assert process.stdin is not None
    process.stdin.write(value + "\n")
    process.stdin.flush()


def finished(process, expected=0):
    stdout, stderr = process.communicate(timeout=BARRIER_TIMEOUT)

    assert process.returncode == expected, stdout + stderr
    assert not stderr, stderr
    assert not stdout, stdout


def export(root):
    return run(
        [
            sys.executable,
            "-m",
            "rst_code_example_pipeline.catalog",
            "--build-dir",
            root,
            "--export",
        ]
    )


@dataclass
class PausedChecker:
    process: subprocess.Popen
    ready: int
    release_descriptor: int

    def wait_for_tools(self):
        reached, _, _ = select.select([self.ready], [], [], BARRIER_TIMEOUT)
        assert reached, "actual checker did not finish its tool phase"
        assert os.read(self.ready, 100) == b"finished-tools\n"

    def release(self):
        os.write(self.release_descriptor, b"!")


@contextmanager
def paused_checker(metadata, *, cwd):
    ready_read, ready_write = os.pipe()
    release_read, release_write = os.pipe()

    try:
        with child(
            WORKERS / "catalog_delayed_checker.py",
            ready_write,
            release_read,
            metadata,
            "--force",
            cwd=cwd,
            pass_fds=(ready_write, release_read),
        ) as process:
            os.close(ready_write)
            os.close(release_read)
            ready_write = release_read = None
            yield PausedChecker(process, ready_read, release_write)
    finally:
        for descriptor in (ready_read, ready_write, release_read, release_write):
            if descriptor is not None:
                os.close(descriptor)


def generation_lesson(value):
    declaration = (
        (SOURCE_FIXTURES / "values.h.in").read_text().replace("@VALUE@", str(value))
    )
    client = (FIXTURES / "generation-client.c").read_text()
    return section(
        "!values.h\n" + declaration, button="no_button", classes="c-nocheck"
    ) + section("!main.c\n" + client)


def counted_compiler(tmp_path, monkeypatch):
    toolchain_info.init_toolchain_info()
    compiler = (
        Path(toolchain_info.TOOLCHAIN_PATH["root"])
        / "gnat"
        / toolchain_info.DEFAULT_VERSION["gnat"]
        / "bin"
        / "gcc"
    )
    version_file = tmp_path / "compiler-version"
    calls = tmp_path / "compile-calls"
    banner = run([compiler, "--version"])
    assert banner.returncode == 0, banner.stderr
    version_file.write_text(banner.stdout)
    proxy = tmp_path / "gcc"
    shutil.copyfile(WORKERS / "compiler_proxy.py", proxy)
    proxy.chmod(0o755)
    environment = configured_tool_environment(tmp_path, {"gcc": proxy})

    for key in ("PYTHONPATH", "PIPELINE_TEST_TOOLCHAIN_ROOT"):
        monkeypatch.setenv(key, environment[key])

    monkeypatch.setenv("PIPELINE_TEST_REAL_COMPILER", str(compiler))
    monkeypatch.setenv("PIPELINE_TEST_COMPILER_VERSION_FILE", str(version_file))
    monkeypatch.setenv("PIPELINE_TEST_COMPILER_CALLS_FILE", str(calls))
    return calls


def legacy_result(actual):
    """Bind a fixed old evidence shape to this real checked example and tools."""
    value = json.loads((FIXTURES / "legacy-result.json").read_text())

    for field in ("text_hash", "text_hash_short", "fingerprint", "timestamp"):
        value[field] = actual[field]

    for name, phase in value["checks"].items():
        phase["timestamp"] = actual["checks"][name]["timestamp"]
        phase["version"] = actual["checks"][name]["version"]

    assert "cmdline" not in value["checks"]["BUILD"]
    return value


def selected_aliases():
    toolchain_info.init_toolchain_info()
    selected = Path(toolchain_info.TOOLCHAIN_PATH["selected"])
    return {
        path.name: (path.readlink(), path.lstat().st_ino) for path in selected.iterdir()
    }
