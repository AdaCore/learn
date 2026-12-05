"""Readable sources, configured workers, and bounded parallel observations."""

from contextlib import contextmanager
from concurrent.futures import Future

from rst_code_example_pipeline import check_projects as cp, workers
import copy
import json
import os
from pathlib import Path
import shutil
import sys
import time
from typing import Any
from itertools import cycle, islice

from rst_code_example_pipeline import toolchain_info

import pytest

from .catalog_process_helpers import child
from . import process_supervisor
from .environment_helpers import install_tool
from .identity_helpers import section
from .inventory_helpers import extract_cli as _extract_cli
from .process_helpers import run_process

WORKERS = Path(__file__).parent / "process_support"
FIXTURES = Path(__file__).parent / "fixtures" / "parallel"
BUILD_NAME = "build"
LESSON_NAME = "lesson.rst"
SELECTION_NAME = "selected.json"
PROJECTS = ("Alpha", "Beta", "Gamma")
RETAINED_SELECTION = "retained selection bytes"


def _program(project, result=0):
    body = (FIXTURES / "main.c.in").read_text()
    body = body.replace("@PROJECT@", project).replace("@RESULT@", str(result))
    return section("!main.c\n" + body, project=project)


def _corpus(directory, projects=(("Alpha", 0), ("Beta", 1), ("Gamma", 0))):
    directory.mkdir(parents=True, exist_ok=True)
    source, build = directory / LESSON_NAME, directory / BUILD_NAME
    source.write_text("".join(_program(name, result) for name, result in projects))
    _extract_cli(source, build)
    return source, build


def _file_state(directory):
    return {
        str(path): (path.read_bytes(), path.stat().st_mtime_ns)
        for path in directory.rglob("*")
        if path.is_file()
    }


def _wait_state(path, predicate, process, timeout=20):
    deadline = time.monotonic() + timeout
    observed = None
    while time.monotonic() < deadline:
        if path.exists():
            observed = json.loads(path.read_text())
            if predicate(observed):
                return observed
        if process.poll() is not None:
            stdout, stderr = process.communicate(timeout=5)
            pytest.fail("checking exited before the tool barrier: " + stdout + stderr)
        time.sleep(0.02)
    pytest.fail("tool barrier not reached: " + repr(observed))


def _controlled_configuration(tmp_path, wait=False, crash=False):
    compiler = shutil.which("gcc")
    assert compiler is not None
    root = tmp_path / "configured tool roots"
    state, release = tmp_path / "tool-entries.json", tmp_path / "release-tools"
    gcc = root / "gnat" / "fixture" / "bin" / "gcc"
    gcc.parent.mkdir(parents=True)
    shutil.copyfile(WORKERS / "compiler_barrier.py", gcc)
    gcc.chmod(0o755)
    gcc.with_suffix(".json").write_text(
        json.dumps(
            {
                "compiler": str(Path(compiler).resolve()),
                "state": str(state),
                "release": str(release),
                "wait": wait,
                "crash": crash,
                "failing_project": PROJECTS[1],
            }
        )
    )
    for family, commands in {
        "gnat": ["gnat", "gnatchop"],
        "gprbuild": ["gprbuild", "gprclean"],
        "gnatprove": ["gnatprove"],
    }.items():
        for command in commands:
            path = root / family / "fixture" / "bin" / command
            path.parent.mkdir(parents=True, exist_ok=True)
            install_tool(path, "fixture-" + command)

    config: dict[str, Any] = {
        "paths": {
            "root": str(root),
            "selected": str(root / "selected"),
            "default": str(root / "default"),
        },
        "defaults": {family: "fixture" for family in ("gnat", "gnatprove", "gprbuild")},
        "versions": {
            family: ["fixture"] for family in ("gnat", "gnatprove", "gprbuild")
        },
    }
    return config, state, release


@contextmanager
def _start_check(build, config, jobs, **options):
    with child(
        WORKERS / "configured_check.py",
        build,
        json.dumps(config),
        jobs,
        json.dumps(options),
    ) as process:
        process_supervisor.register_process(process)
        yield process


@contextmanager
def _start_single(metadata, config, attempt):
    with child(
        WORKERS / "single_check.py", metadata, json.dumps(config), attempt
    ) as process:
        process_supervisor.register_process(process)
        yield process


def _finish(process, expected, *, timeout: float = process_supervisor.CHECK_TIMEOUT):
    return process_supervisor.finish(process, expected, timeout=timeout)


def _check(
    build,
    config,
    jobs,
    *,
    expected,
    timeout: float = process_supervisor.CHECK_TIMEOUT,
    **options
):
    with _start_check(build, config, jobs, **options) as process:
        return _finish(process, expected, timeout=timeout)


def _normalized_evidence(value):
    result = copy.deepcopy(value)
    result.pop("timestamp", None)
    for phase in result["checks"].values():
        phase.pop("timestamp", None)
    return result


def install_completed_pool(monkeypatch, failure, expected_configuration):
    """Deliver futures out of order while observing every submitted contract."""
    seen, observed, pending = [], [], []

    class ObservedFuture(Future):
        project: str

        def exception(self, *args, **kwargs):
            observed.append((self.project, "exception"))
            return super().exception(*args, **kwargs)

        def result(self, *args, **kwargs):
            observed.append((self.project, "result"))
            if self.project == "Beta" and failure == "result":
                raise RuntimeError("result delivery failed")
            return super().result(*args, **kwargs)

    class Pool:
        def __init__(self, max_workers, mp_context):
            assert max_workers == 2 and mp_context.get_start_method() == "spawn"

        def __enter__(self):
            return self

        def __exit__(self, *args):
            return False

        def submit(self, target, block, path, options):
            assert target is workers.check_record

            assert isinstance(options, workers.CheckOptions)
            assert options.defer_inventory_for is not None
            assert Path(path).is_relative_to(options.defer_inventory_for)

            assert (
                options.verbose,
                options.all_diagnostics,
                options.max_columns,
                options.force_checks,
                options.reuse_previous,
            ) == (True, True, 37, True, False)

            assert json.loads(options.configuration) == expected_configuration
            seen.append(block.project)
            if block.project == "Beta" and failure == "submit":
                raise OSError("submission failed")
            future = ObservedFuture()
            future.project = block.project
            pending.append(future)
            if block.project == "Gamma":
                # Completion order differs from required presentation order.
                for item in reversed(pending):
                    if item.project == "Beta" and failure in {
                        "exception",
                        "base_exception",
                    }:
                        item.set_exception(
                            RuntimeError("worker failed")
                            if failure == "exception"
                            else KeyboardInterrupt("worker interrupted")
                        )
                    else:
                        item.set_result(
                            workers.CheckResult(
                                item.project == "Beta",
                                item.project == "Beta" and failure == "storage",
                                "start-"
                                + item.project
                                + "\nend-"
                                + item.project
                                + "\n",
                                "stderr-" + item.project + "\n",
                            )
                        )
            return future

    monkeypatch.setattr(cp, "ProcessPoolExecutor", Pool)
    return seen, observed


def installed_configurations():
    """Exercise every installed family version without requiring one host image.

    The configured defaults form the first row. Cycling shorter family lists
    covers their independent combinations without a Cartesian-product suite.
    Missing defaults remain visible execution failures in the real-tool test.
    """
    toolchain_info.init_toolchain_info()
    root = Path(toolchain_info.TOOLCHAIN_PATH["root"])
    choices = []

    for family, command in (
        ("gnat", "gcc"),
        ("gprbuild", "gprbuild"),
        ("gnatprove", "gnatprove"),
    ):
        default = toolchain_info.DEFAULT_VERSION[family]
        directory = root / family
        installed = (
            sorted(
                path.name
                for path in directory.iterdir()
                if path.is_dir() and (path / "bin" / command).is_file()
            )
            if directory.is_dir()
            else []
        )
        choices.append(
            [default, *(version for version in installed if version != default)]
        )

    count = max(map(len, choices))
    rows = list(zip(*(islice(cycle(versions), count) for versions in choices)))
    older_compiler = choices[0][len(choices[0]) // 2]
    rows.append((older_compiler, choices[1][0], choices[2][0]))
    return list(dict.fromkeys(rows))
