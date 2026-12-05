"""Explicit bodies, independent observations, and real-tool collision histories."""

from dataclasses import dataclass
import hashlib
import json
import os
from pathlib import Path
import shutil
from typing import Any, NamedTuple

from rst_code_example_pipeline import (
    blocks,
    catalog,
    constants,
    inventory,
    identities,
    toolchain_info,
)

from .identity_helpers import (
    LESSON_NAME,
    PROJECT_NAME,
    RUN_LOG_NAME,
    SELECTION_NAME,
    WARM_CHECK_MESSAGE,
    section,
)
from .inventory_helpers import BUILD_NAME, SOURCE_NAME, records
from .process_helpers import run_process
from .toolchain_fixtures import PROCESS_SUPPORT, configured_tool_environment

FIXTURES = Path(__file__).parent / "fixtures" / "collisions"
PUBLIC_HASHES = json.loads((FIXTURES / "public-hashes.json").read_text())
SHORT_HASH = PUBLIC_HASHES["short"]
LONG_HASH = PUBLIC_HASHES["long"]
STARTUP = PROCESS_SUPPORT / "startup"
VALUES_NAME = "values.h"
ADA_NAME = "main.adb"
UNRELATED_PROJECT = "Unrelated"
HISTORY = (("alpha", True), ("bravo", False), ("cello", True))


class ContextIdentity(NamedTuple):
    path: Path
    public_reference: str
    body: str
    contribution_key: str
    effective_sources: dict | None
    check_fingerprint: str
    timestamp: float


class ChoppedIdentity(NamedTuple):
    path: Path
    public_reference: str
    contribution_key: str


def fixture_body(name, **values):
    body = (FIXTURES / name).read_text()
    for name, value in values.items():
        body = body.replace("@" + name.upper() + "@", str(value))

    return body


def body(status=0):
    return fixture_body("body.c.in", status=status)


def block(source, text, **changes):
    fields: dict[str, Any] = dict(
        rst_file=str(source),
        line_start=4,
        line_end=12,
        text=text,
        language="c",
        project=PROJECT_NAME,
        main_file=SOURCE_NAME,
        gnat_version=[],
        gnatprove_version=[],
        gprbuild_version=[],
        compiler_switches=[],
        classes=[],
        manual_chop=True,
        buttons=["run"],
        accumulated_text_hash=LONG_HASH,
        accumulated_text_hash_short=SHORT_HASH,
    )
    fields.update(changes)
    return blocks.CodeBlock(**fields)


def write_record(root, current, suffix="", subtree="projects"):
    directory = (
        root / subtree / current.project.replace(".", "/") / (current.accumulated_text_hash_short + suffix)
    )
    directory.mkdir(parents=True, exist_ok=True)
    from rst_code_example_pipeline.chop import manual_chop

    sources = manual_chop(current.text.splitlines())
    current.source_files = [source.basename for source in sources]
    for source in sources:
        (directory / source.basename).write_text(source.content)
    current.accumulated_text_hash = hashlib.sha512(
        identities.example_bytes(directory, current, current.source_files)
    ).hexdigest()
    current.to_json_file(str(directory / constants.BLOCK_INFO_FILENAME))
    return directory


def sha(text):
    return hashlib.sha512(text.encode("utf-8")).hexdigest()


def text_hash(text):
    return hashlib.sha512(text.encode("utf-8")).hexdigest()


def collision_environment(directory, *, count_compiler=False, environment=None):
    counter = None
    selected = dict(os.environ) if environment is None else dict(environment)
    if count_compiler:
        toolchain_info.init_toolchain_info()
        compiler = (
            Path(toolchain_info.TOOLCHAIN_PATH["root"])
            / "gnat"
            / toolchain_info.DEFAULT_VERSION["gnat"]
            / "bin"
            / "gcc"
        )

        assert compiler.is_file()

        counter = directory / "compiler-calls"
        delegate = directory / "count-gcc"
        shutil.copyfile(PROCESS_SUPPORT / "compiler_counter.py", delegate)
        delegate.chmod(0o755)
        selected = configured_tool_environment(directory, {"gcc": delegate})
        selected.update(
            PIPELINE_TEST_REAL_COMPILER=str(compiler),
            PIPELINE_TEST_COMPILER_CALLS_FILE=str(counter),
        )

    paths = selected.get("PYTHONPATH", "").split(os.pathsep)
    if str(STARTUP) not in paths:
        selected["PYTHONPATH"] = os.pathsep.join([str(STARTUP), *filter(None, paths)])

    selected["PIPELINE_TEST_PUBLIC_HASHES"] = json.dumps(
        {"short": SHORT_HASH, "long": LONG_HASH}
    )
    return selected, counter


def run(environment, command, *arguments, cwd):
    return run_process([command, *map(str, arguments)], env=environment, cwd=cwd)


def extract(environment, source, build, selection):
    result = run(
        environment,
        "extract-code",
        "--build-dir",
        build,
        "--extracted_projects",
        selection,
        source,
        cwd=source.parent,
    )

    assert result.returncode == 0, result.stdout + result.stderr

    return records(build, source)


def file_state(directory):
    return {
        path.relative_to(directory).as_posix(): (
            path.read_bytes(),
            path.stat().st_mtime_ns,
        )
        for path in directory.rglob("*")
        if path.is_file()
    }


def warm_check(environment, source, build, selection, path, raw, counter):
    before = file_state(path.parent)
    compile_calls = counter.read_bytes() if counter is not None else None
    result = run(
        environment,
        "check-code",
        "--extracted_projects",
        selection,
        "--verbose",
        cwd=source.parent,
    )

    assert result.returncode == (0 if raw["status_ok"] else 1), (
        result.stdout + result.stderr
    )
    assert result.stdout.count(WARM_CHECK_MESSAGE) == 1
    assert catalog.Catalog(build).result(path.relative_to(build).as_posix()) == raw
    assert file_state(path.parent) == before

    if counter is not None:
        assert counter.read_bytes() == compile_calls


@dataclass
class CheckedBody:
    marker: str
    expected_status: bool
    path: Path
    block: blocks.CodeBlock
    raw: dict[str, Any]
    record: dict[str, Any]
    compiler_before: bytes
    compiler_after: bytes
    output: str
    source: str


def check_body(environment, source, build, selection, counter, marker, status):
    source.write_text(
        section(fixture_body("history.c.in", marker=marker, status=0 if status else 1))
    )
    found = extract(environment, source, build, selection)

    assert len(found) == 1

    path, current = found[0]
    reference = path.relative_to(build).as_posix()

    assert catalog.Catalog(build).result(reference) is None

    before = counter.read_bytes() if counter.exists() else b""

    checked = run(
        environment,
        "check-code",
        "--extracted_projects",
        selection,
        "--verbose",
        cwd=source.parent,
    )

    assert checked.returncode == (0 if status else 1), checked.stdout + checked.stderr
    assert WARM_CHECK_MESSAGE not in checked.stdout

    raw = catalog.Catalog(build).result(reference)

    assert raw is not None

    record = inventory.Inventory(build).sources[str(source)]["records"][reference]
    return CheckedBody(
        marker,
        status,
        path,
        current,
        raw,
        record,
        before,
        counter.read_bytes(),
        (path.parent / RUN_LOG_NAME).read_text(),
        (path.parent / SOURCE_NAME).read_text(),
    )
