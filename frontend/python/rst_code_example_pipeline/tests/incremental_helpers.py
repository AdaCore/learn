"""Private Git repositories, source inputs, and retained-output observations."""

import json
import os
from pathlib import Path
import sys
from typing import Any

from rst_code_example_pipeline import constants, inventory
from rst_code_example_pipeline import extraction_cache
from rst_code_example_pipeline.checks import BlockCheck

from .identity_helpers import FIXTURES as IDENTITY_FIXTURES, RUN_LOG_NAME, run, section
from .inventory_helpers import (
    PRAGMA_FILENAME,
    PROJECT_FILENAME,
    SCHEMA_REFERENCE,
    SOURCE_NAME,
    extract_cli,
    program,
    records as source_records,
    schema_sources,
    write_record,
)
from .process_helpers import run_process

FIXTURES = Path(__file__).parent / "fixtures" / "incremental"
PROCESS_SUPPORT = Path(__file__).parent / "process_support"
BUILD_NAME = "build"
REPOSITORY_NAME = "repository"
SCOPE_NAME = "scope"
LESSON_NAME = "lesson.rst"
OTHER_LESSON_NAME = "other.rst"
HINT_NAME = "hint.rst"
SELECTION_NAME = "selected.json"
UNCHANGED_COUNTS = {"parse": 0, "manual": 0, "compiler": 0}
UNKNOWN_REVISION = "not-a-revision"
RECORDED_EXTRACTION_KEY = "a" * 64
SCOPED_FIRST = f"{SCOPE_NAME}/a.rst"
SCOPED_SECOND = f"{SCOPE_NAME}/b.rst"
SCOPED_LESSON = f"{SCOPE_NAME}/{LESSON_NAME}"


def git(directory, *arguments):
    environment = dict(os.environ, GIT_OPTIONAL_LOCKS="0")
    result = run_process(
        ["git", "-C", str(directory), *map(str, arguments)], env=environment
    )

    assert result.returncode == 0, result.stdout + result.stderr
    return result.stdout.strip()


def repository(directory, *, git_directory=None):
    directory.mkdir(parents=True, exist_ok=True)
    arguments = ["init", "-q"]

    if git_directory is not None:
        arguments.extend(["--separate-git-dir", git_directory])

    git(directory, *arguments)
    git(directory, "config", "user.name", "Incremental fixture")
    git(directory, "config", "user.email", "fixture@example.invalid")


def commit(directory):
    git(directory, "add", "--all")
    git(directory, "commit", "-qm", "Record fixture sources")
    return git(directory, "rev-parse", "HEAD")


def baseline(tmp_path, names=(LESSON_NAME,)):
    root = tmp_path / BUILD_NAME
    store = inventory.Inventory(root)
    saved = []

    for index, name in enumerate(names):
        source = tmp_path / name
        source.parent.mkdir(parents=True, exist_ok=True)
        source.write_text(f"Source input {index}.\n")
        reference, path, block = write_record(root, source, project=f"Project{index}")
        block.extraction = {
            "key": RECORDED_EXTRACTION_KEY,
            "inputs": extraction_cache.inputs(block),
        }
        block.to_json_file(str(path))
        store.replace_source(
            str(source),
            inventory.digest(source.read_bytes()),
            [reference],
            True,
            extraction=extraction_cache.source_provenance(),
        )
        saved.append((source, reference, path, block))

    return store, saved


def deletion_baseline(tmp_path, *, legacy):
    if not legacy:
        return baseline(tmp_path, (LESSON_NAME, OTHER_LESSON_NAME))

    root = tmp_path / BUILD_NAME
    source = tmp_path / LESSON_NAME
    other = tmp_path / OTHER_LESSON_NAME
    source.write_text("Deleted source.\n")
    other.write_text("Retained source.\n")
    owned = write_record(root, source, project="Deleted", legacy=True)
    unrelated = write_record(root, other, legacy=True)

    # The fixed schema fixture supplies a real pre-catalog inventory. Only its
    # unrelated owner is indexed; the deleted owner's old metadata is discoverable.
    old_path = unrelated[1]
    expected_path = root / SCHEMA_REFERENCE
    old_path.parent.rename(expected_path.parent)
    unrelated = (SCHEMA_REFERENCE, expected_path, unrelated[2])
    store = inventory.Inventory(root)
    store.path.parent.mkdir(parents=True, exist_ok=True)
    store.path.write_text(json.dumps({"schema": 1, "sources": schema_sources(other)}))

    return inventory.Inventory(root), [(source, *owned), (other, *unrelated)]


def context_lesson(values, *, repaired=False):
    declaration = (IDENTITY_FIXTURES / "values.h.in").read_text()
    client = (FIXTURES / "context-client.c").read_text()

    if repaired:
        client = client.replace("return VALUE;", "return VALUE == 1 ? 0 : 1;")

    examples = []

    for value in values:
        body = "!values.h\n" + declaration.replace("@VALUE@", str(value))
        examples.append(section(body, button="no_button", classes="c-nocheck"))
        examples.append(section("!main.c\n" + client))

    return "".join(examples)


def evidence(directory):
    return {
        path: (path.read_bytes(), path.stat().st_mtime_ns)
        for path in directory.rglob("*")
        if path.is_file()
    }


def assert_evidence_unchanged(before):
    assert {
        path: (path.read_bytes(), path.stat().st_mtime_ns) for path in before
    } == before


def remove_baseline(store, saved):
    store.sources.pop(str(saved[0]))
    store.save()


def mark_incomplete(store, saved):
    store.sources[str(saved[0])]["complete"] = False
    store.save()


def change_document_bytes(store, saved):
    source = saved[0]
    source.write_bytes(source.read_bytes() + b"changed")


def change_metadata_bytes(store, saved):
    path = saved[2]
    path.write_bytes(path.read_bytes() + b"\n")


def remove_metadata(store, saved):
    saved[2].unlink()


def change_source_file(store, saved):
    (saved[2].parent / SOURCE_NAME).write_bytes(b"changed materialized bytes")


def change_project_file(store, saved):
    (saved[2].parent / PROJECT_FILENAME).write_bytes(b"changed materialized bytes")


def change_pragma_file(store, saved):
    (saved[2].parent / PRAGMA_FILENAME).write_bytes(b"changed materialized bytes")


def remove_materialized_source(store, saved):
    (saved[2].parent / SOURCE_NAME).unlink()


def add_unexpected_source(store, saved):
    (saved[2].parent / "unexpected.c").write_text("int extra;\n")


def change_source_provenance(store, saved):
    store.sources[str(saved[0])]["extraction"] = {"revision": "old"}
    store.save()


def remove_chopping_provenance(store, saved):
    source, reference, path, block = saved
    block.extraction = None
    block.to_json_file(str(path))
    store.replace_source(
        str(source),
        inventory.digest(source.read_bytes()),
        [reference],
        True,
        extraction=extraction_cache.source_provenance(),
    )


BASELINE_DAMAGES = (
    remove_baseline,
    mark_incomplete,
    change_document_bytes,
    change_metadata_bytes,
    remove_metadata,
    change_source_file,
    change_project_file,
    change_pragma_file,
    remove_materialized_source,
    add_unexpected_source,
    change_source_provenance,
    remove_chopping_provenance,
)


def instrumented_extract(source, build, selection, *options, cwd):
    counts_path = build.parent / (selection.stem + "-counts.json")
    arguments = [
        sys.executable,
        PROCESS_SUPPORT / "incremental_extract.py",
        counts_path,
        "--build-dir",
        build,
        "--extracted_projects",
        selection,
        source,
        *options,
    ]
    environment = dict(os.environ, GIT_OPTIONAL_LOCKS="0")
    result = run_process(list(map(str, arguments)), cwd=cwd, env=environment)

    assert counts_path.is_file(), result.stdout + result.stderr
    return result, json.loads(counts_path.read_text())


def assert_context_results(build, source, expected_values, expected_returncodes):
    clients = [
        (path, block) for path, block in source_records(build, source) if block.run_it
    ]
    assert len(clients) == len(expected_values) == len(expected_returncodes)

    for (path, _), value, returncode in zip(
        clients, expected_values, expected_returncodes
    ):
        assert f"value={value}" in (path.parent / RUN_LOG_NAME).read_text()
        checked = BlockCheck.from_json_file(
            str(path.parent / constants.BLOCK_CHECKS_FILENAME)
        )
        assert checked is not None
        assert checked.status_ok is (returncode == 0)
        assert checked.checks["RUN"].status_ok is (returncode == 0)


def semantic_state(build, source):
    """Compare observable incremental and fresh results without timing noise."""
    entry = inventory.Inventory(build).sources[str(source)]
    result: dict[str, Any] = {
        "sha256": entry["sha256"],
        "complete": entry["complete"],
        "extraction": entry.get("extraction"),
        "records": {},
    }

    for reference, row in entry["records"].items():
        path = build / reference
        checked = BlockCheck.from_json_file(
            str(path.parent / constants.BLOCK_CHECKS_FILENAME)
        )
        run_log = path.parent / RUN_LOG_NAME
        result["records"][row["block"]["occurrence_id"]] = {
            "block": row["block"],
            "fingerprint": row["fingerprint"],
            "files": {name: (path.parent / name).read_bytes() for name in row["files"]},
            "status": None if checked is None else checked.status_ok,
            "check_fingerprint": None if checked is None else checked.fingerprint,
            "phases": (
                None
                if checked is None
                else {
                    name: (phase.status_ok, phase.returncode)
                    for name, phase in checked.checks.items()
                }
            ),
            "run_output": (
                run_log.read_text().replace(str(build), "<build>")
                if run_log.exists()
                else None
            ),
        }

    return result
