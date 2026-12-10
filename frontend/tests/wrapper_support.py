"""Input fixtures and bounded command observations for the compilation wrapper."""

from dataclasses import dataclass
import json
import os
from pathlib import Path
import runpy
import signal
import subprocess
import sys
from types import SimpleNamespace

from rst_code_example_pipeline import blocks, constants, inventory
from rst_code_example_pipeline.checks import BlockCheck

WRAPPER = Path(__file__).with_name("compile_blocks.py")
FIXTURES = Path(__file__).parent / "fixtures" / "wrapper"
LESSON_NAME = "lesson.rst"
LITERAL_LESSON_NAME = "lesson; touch marker #.rst"
BUILD_NAME = "build"
SPACED_BUILD_NAME = "build with spaces"
SELECTION_PATTERN = "extracted_projects_*.json"
SELECTION_OPTION = "--extracted_projects"
DEFAULT_OUTPUT = "wrapper output"
ORIGINAL_OUTPUT = "original output"
CHANGED_OUTPUT = "changed output"
UNRELATED_PROJECT = "Unrelated"
RUN_LOG_NAME = "run.log"
COMMAND_TIMEOUT = 120
CLEANUP_TIMEOUT = 5


def program(project="Example", result=0, output=DEFAULT_OUTPUT):
    body = (FIXTURES / "main.c.in").read_text()
    body = body.replace("@OUTPUT@", output).replace("@RESULT@", str(result))
    indented = "\n".join("   " + line for line in body.splitlines())
    return f".. code:: c project={project} main=main.c run_button\n\n   !main.c\n{indented}\n\n"


def command(arguments, *, cwd, env=None):
    """Run a private process group and bound cleanup of that group on failure."""
    process = subprocess.Popen(
        list(map(str, arguments)),
        cwd=cwd,
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        start_new_session=True,
    )

    try:
        stdout, stderr = process.communicate(timeout=COMMAND_TIMEOUT)
    except BaseException:
        try:
            os.killpg(process.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass

        try:
            process.communicate(timeout=CLEANUP_TIMEOUT)
        except subprocess.TimeoutExpired:
            assert process.stdout is not None
            assert process.stderr is not None
            process.stdout.close()
            process.stderr.close()
            process.wait(timeout=CLEANUP_TIMEOUT)

        raise

    return subprocess.CompletedProcess(arguments, process.returncode, stdout, stderr)


def run_wrapper(arguments, cwd, env=None):
    environment = dict(os.environ if env is None else env, GIT_OPTIONAL_LOCKS="0")
    return command([sys.executable, WRAPPER, *arguments], cwd=cwd, env=environment)


def git(root, *arguments):
    result = command(
        ["git", "-C", root, *arguments],
        cwd=root,
        env=dict(os.environ, GIT_OPTIONAL_LOCKS="0"),
    )

    assert result.returncode == 0, result.stdout + result.stderr
    return result.stdout.strip()


def commit(root, message):
    git(root, "add", "--all")
    git(root, "commit", "-qm", message)


def initialize_repository(directory):
    directory.mkdir(parents=True, exist_ok=True)
    git(directory, "init", "-q")
    git(directory, "config", "user.name", "Wrapper fixture")
    git(directory, "config", "user.email", "fixture@example.invalid")


def evidence(directory):
    return {
        path: (path.read_bytes(), path.stat().st_mtime_ns)
        for path in directory.rglob("*")
        if path.is_file()
    }


def assert_existing_evidence_unchanged(before):
    assert {
        path: (path.read_bytes(), path.stat().st_mtime_ns) for path in before
    } == before


def selection_argument(command):
    return Path(command[command.index(SELECTION_OPTION) + 1])


def mock_wrapper(monkeypatch, arguments, *, extraction=0, checking=0, publish=True):
    calls = []

    def child(command):
        assert isinstance(command, list), "child commands must be literal argv"
        calls.append(command.copy())

        if command[0] == "extract-code":
            if isinstance(extraction, OSError):
                raise extraction

            if publish:
                Path(command[command.index("--build-dir") + 1]).mkdir(parents=True, exist_ok=True)
                selection = selection_argument(command)
                selection.parent.mkdir(parents=True, exist_ok=True)
                selection.write_text(json.dumps({"projects": {}, "records": {}}))

            return SimpleNamespace(returncode=extraction)

        assert command[0] == "check-code"
        assert json.loads(selection_argument(command).read_text())["records"] == {}

        if isinstance(checking, OSError):
            raise checking

        return SimpleNamespace(returncode=checking)

    monkeypatch.setattr(subprocess, "run", child)
    monkeypatch.setattr(sys, "argv", [str(WRAPPER), *map(str, arguments)])
    status = 0

    try:
        runpy.run_path(str(WRAPPER), run_name="__main__")
    except SystemExit as error:
        status = error.code

    return status, calls


def only_record(build, source):
    entry = inventory.Inventory(build).sources[str(source)]
    assert len(entry["records"]) == 1
    reference = next(iter(entry["records"]))
    return build / reference


def assert_actual_check(path, *, succeeded, output=None):
    checked = BlockCheck.from_json_file(
        str(path.parent / constants.BLOCK_CHECKS_FILENAME)
    )

    assert checked is not None
    assert checked.status_ok is succeeded
    metadata = blocks.CodeBlock.from_json_file(str(path))
    assert metadata is not None
    for name in ("text_hash", "text_hash_short", "accumulated_text_hash", "accumulated_text_hash_short"):
        assert getattr(checked, name) == getattr(metadata, name)

    if output is not None:
        assert output in (path.parent / RUN_LOG_NAME).read_text()


@dataclass
class History:
    repository: Path
    build: Path
    source: Path
    unrelated_source: Path
    unrelated_entry: dict
    unrelated_evidence: dict
    historical_selections: dict


def seeded_history(tmp_path):
    repository = tmp_path / "repository"
    initialize_repository(repository)
    source = repository / LITERAL_LESSON_NAME
    unrelated = repository / "unrelated.rst"
    source.write_text(program(output=ORIGINAL_OUTPUT))
    unrelated.write_text(program(UNRELATED_PROJECT, result=1))
    commit(repository, "Record fixture sources")
    build = tmp_path / SPACED_BUILD_NAME

    seeded = run_wrapper(
        ["--keep_files", "--build-dir", build, source, unrelated], repository
    )

    assert seeded.returncode == 1, seeded.stdout + seeded.stderr
    assert build.is_dir()
    assert_actual_check(
        only_record(build, source), succeeded=True, output=ORIGINAL_OUTPUT
    )
    assert_actual_check(only_record(build, unrelated), succeeded=False)
    retained = inventory.Inventory(build).sources[str(unrelated)]
    retained_evidence = evidence(only_record(build, unrelated).parent)
    assert not list(build.glob(SELECTION_PATTERN))
    historical = build / "extracted_projects_earlier.json"
    historical.write_text('{"projects": {}, "records": {}}')
    selections = {historical: historical.read_bytes()}

    return History(
        repository, build, source, unrelated, retained, retained_evidence, selections
    )


def change_selected_source(history):
    history.source.write_text(program(output=CHANGED_OUTPUT))
    changed = run_wrapper(
        ["--build-dir", history.build, history.source, "--since-commit", "HEAD"],
        history.repository,
    )

    assert changed.returncode == 0, changed.stdout + changed.stderr
    assert_actual_check(
        only_record(history.build, history.source),
        succeeded=True,
        output=CHANGED_OUTPUT,
    )
    return history
