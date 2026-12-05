"""Explicit catalog evidence fixtures and independent process observations."""

import json
import os
from pathlib import Path
import sys
from typing import Any, NamedTuple

from rst_code_example_pipeline import blocks, catalog, checks, constants, inventory

from .inventory_helpers import (
    BUILD_NAME,
    stored as _stored,
    write_record as _write_record,
    sha as _sha,
)
from .identity_helpers import LESSON_NAME
from .process_helpers import run_process

FIXTURES = Path(__file__).parent / "fixtures" / "catalog"
READER = Path(__file__).parent / "process_support" / "catalog_reader.py"
BUILD_VERSION = "fixture compiler 'é"
ALTERNATE_VERSION = "different compiler"
STATE_DIRECTORY = ".rst_pipeline"
CATALOG_FILENAME = "catalog.sqlite3"
INVENTORY_FILENAME = "inventory.json"
LOCK_FILENAME = "catalog.lock"
CHILD_PROJECT = "Example.Child"
UNRELATED_PROJECT = "Unrelated"
SOURCE_DOCUMENT_NAME = "source.rst"
OTHER_SOURCE_NAME = "other.rst"


class SourceEvidence(NamedTuple):
    source: Path
    reference: str
    metadata: Path
    block: blocks.CodeBlock
    result: dict[str, Any]


def reopen_catalog(action, root, *arguments):
    return run_process([sys.executable, str(READER), action, str(root), *arguments])


def _evidence(block, status=True, timestamp=123.5) -> dict[str, Any]:
    value = json.loads((FIXTURES / "result.json").read_text())
    value.update(
        text_hash=block.text_hash,
        text_hash_short=block.text_hash_short,
        accumulated_text_hash=block.accumulated_text_hash,
        accumulated_text_hash_short=block.accumulated_text_hash_short,
        status_ok=status,
        timestamp=timestamp,
    )
    for index, phase in enumerate(value["checks"].values()):
        phase["timestamp"] = timestamp + index / 10

    value["checks"]["RUN"].update(status_ok=status, returncode=0 if status else 7)
    return value


def _published(tmp_path, status=True):
    store, source, reference, metadata, block = _stored(tmp_path)
    result = _evidence(block, status)
    token = store.catalog.token(reference)

    assert token is not None

    store.catalog.publish(reference, result, token, result["fingerprint"])
    return store, source, reference, metadata, block, result


def _several_sources(tmp_path):
    store, source, reference, metadata, block, result = _published(tmp_path)
    values = [SourceEvidence(source, reference, metadata, block, result)]
    for index, project in enumerate((CHILD_PROJECT, UNRELATED_PROJECT), 1):
        other = tmp_path / ("source 'é {}.rst".format(index))
        other.write_text("Additional input.\n")
        ref, path, other_block = _write_record(store.root, other, project=project)
        store = inventory.Inventory(store.root)
        store.replace_source(str(other), _sha(other.read_bytes()), [ref], True)
        outcome = _evidence(other_block, status=False, timestamp=200 + index)
        outcome["checks"]["BUILD"]["version"] = ALTERNATE_VERSION
        if index == 1:
            token = store.catalog.token(ref)

            assert token is not None

            store.catalog.publish(ref, outcome, token, outcome["fingerprint"])

        values.append(SourceEvidence(other, ref, path, other_block, outcome))

    return store, values


def _owned_file_state(store):
    """Capture actual occurrence/input bytes and times independently of SQL rows."""
    paths = [path for path in (store.root / "projects").rglob("*") if path.is_file()]
    paths.extend(
        Path(name) for name in store.catalog.source_names() if Path(name).is_file()
    )
    return {str(path): (path.read_bytes(), path.stat().st_mtime_ns) for path in paths}


def _cleanup_source(store, source, operation):
    if operation == "remove":
        store.remove_source(str(source))
    else:
        store.replace_source(
            str(source), inventory.digest(source.read_bytes()), [], True
        )


def _initialize_raw_evidence(tmp_path, mode, field=None, value=None, omitted=False):
    source = tmp_path / LESSON_NAME
    source.write_text("Ordinary UTF8 source input.\n")
    root = tmp_path / BUILD_NAME
    reference, metadata, block = _write_record(root, source)
    store = inventory.Inventory(root)
    record = store.record(reference, str(source))
    sources = {
        str(source): {
            "source_hash": inventory.digest(source.read_bytes()),
            "complete": True,
            "records": {reference: record},
            "projects": inventory.project_fingerprints({reference: record}),
        }
    }
    raw = _evidence(block)
    phase = "RUN"
    if field == "phase_name":
        assert isinstance(value, str)

        raw["checks"][value] = raw["checks"].pop(phase)
        phase = value
    elif field in {"fingerprint", "text_hash"}:
        raw[field] = value
    elif field is not None:
        if omitted:
            raw["checks"][phase].pop(field)
        else:
            raw["checks"][phase][field] = value

    raw["completed_checks"] = sorted(raw["checks"])

    assert catalog.validate_result(raw) == raw

    output = metadata.with_name(constants.BLOCK_CHECKS_FILENAME)
    if omitted:
        output.write_text(json.dumps(raw))
    else:
        checks.BlockCheck(**raw).to_json_file(str(output))
        loaded = checks.BlockCheck.from_json_file(str(output))

        assert loaded is not None
        assert json.loads(
            json.dumps(vars(loaded), default=lambda item: vars(item))
        ) == json.loads(output.read_text())

    expected = json.loads(json.dumps(raw))

    assert json.loads(output.read_text()) == expected

    if field == "logfile" and isinstance(value, str) and "\0" not in value:
        try:
            name = os.fsencode(value)
        except UnicodeEncodeError:
            name = None
        if name is not None:
            (metadata.parent / os.fsdecode(name)).write_bytes(
                b"Actual previous tool output.\n"
            )

            assert (metadata.parent / value).is_file()

    if mode == "initialize":
        store.catalog.initialize(sources, {reference: expected})
    else:
        store.path.parent.mkdir(exist_ok=True)
        store.path.write_text(json.dumps({"schema": 1, "sources": sources}))
        store = inventory.Inventory(root)
        store.adopt_legacy()

    assert store.catalog.exists

    return store, reference, metadata, expected, phase
