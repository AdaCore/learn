"""The catalog owns current records while preserving explicit JSON exports."""

import json
import os
from pathlib import Path
import copy
import errno
import re
import shutil
import sqlite3
import stat
import sys
from typing import Any

import pytest

from rst_code_example_pipeline import (
    blocks,
    cache,
    catalog,
    check_projects,
    checks,
    constants,
    inventory,
)
from rst_code_example_pipeline import extract_projects as ep
from rst_code_example_pipeline.inventory import CheckSession
from .inventory_helpers import (
    BUILD_NAME,
    SOURCE_NAME,
    write_record as _write_record,
    stored as _stored,
)
from .identity_helpers import LESSON_NAME, PROJECT_NAME
from .catalog_helpers import legacy_store
from .catalog_test_fixtures import (
    BUILD_VERSION,
    ALTERNATE_VERSION,
    UNRELATED_PROJECT,
    SOURCE_DOCUMENT_NAME,
    OTHER_SOURCE_NAME,
    STATE_DIRECTORY,
    CATALOG_FILENAME,
    INVENTORY_FILENAME,
    LOCK_FILENAME,
    _evidence,
    _published,
    _several_sources,
    _owned_file_state,
    _cleanup_source,
    _initialize_raw_evidence,
    reopen_catalog,
)
from .process_helpers import run_process
from .json_fixtures import replace_field
from .catalog_lifetime_fixtures import (
    OBSOLETE_PROJECT,
    begin_owner_history,
    recreate_owner,
    warm_evidence_state,
    legacy_cleanup_case,
    fail_first_cleanup,
    invalidate_legacy_cleanup,
)


# ---------------------------------------------------------------------------
# Preserving legacy inventory without a catalog
# ---------------------------------------------------------------------------

class TestCatalogExport:
    def test_deferred_inventory_refresh_keeps_result_export_immediate(self, tmp_path):
        state, source, reference, metadata, block, previous = _published(tmp_path)
        store = state.catalog
        token = store.token(reference)
        assert token is not None
        result = _evidence(block, status=False, timestamp=previous["timestamp"] + 1)
        export = store.path.parent / INVENTORY_FILENAME
        before = export.read_bytes()

        store.publish(reference, result, token, result["fingerprint"], export_inventory=False)

        assert export.read_bytes() == before
        assert store.result(reference) == result
        saved = metadata.with_name(constants.BLOCK_CHECKS_FILENAME)
        assert json.loads(saved.read_text()) == result

        store.refresh_inventory_export()

        records = json.loads(export.read_text())["sources"][str(source)]["records"]
        summary = records[reference]["check"]
        assert summary["status_ok"] is False
        assert summary["timestamp"] == result["timestamp"]
        assert summary["last_successful"]["timestamp"] == previous["timestamp"]

    def test_refresh_preserves_a_current_inventory_export(self, tmp_path):
        state, *_ = _stored(tmp_path)
        # A rewrite would discard this valid but noncanonical formatting.
        original = state.path.read_bytes() + b"\n\n"
        state.path.write_bytes(original)
        modified = state.path.stat().st_mtime_ns

        state.catalog.refresh_inventory_export()

        assert state.path.read_bytes() == original
        assert state.path.stat().st_mtime_ns == modified

    @pytest.mark.parametrize(
        "contents", [None, b"{", b"\xff"], ids=["missing", "invalid-json", "invalid-utf8"]
    )
    def test_refresh_restores_the_inventory_from_the_catalog(self, tmp_path, capsys, contents):
        state, *_ = _stored(tmp_path)
        expected = json.loads(state.path.read_bytes())
        if contents is None:
            state.path.unlink()
        else:
            state.path.write_bytes(contents)

        state.catalog.refresh_inventory_export()

        assert json.loads(state.path.read_bytes()) == expected
        diagnostic = f"{state.path}: Regenerating invalid inventory JSON"
        assert (diagnostic in capsys.readouterr().out) == (contents is not None)

    @pytest.mark.parametrize("interface", ["api", "module_cli", "refresh"])
    def test_missing_catalog_export_preserves_legacy_inventory(
        self, tmp_path, interface
    ):
        root = tmp_path / BUILD_NAME
        state = root / STATE_DIRECTORY
        state.mkdir(parents=True)
        source = tmp_path / LESSON_NAME
        source.write_text("Legacy source.\n")
        path = state / INVENTORY_FILENAME
        payload = {
            "schema": 1,
            "sources": {
                str(source): {
                    "source_hash": None,
                    "complete": False,
                    "records": {},
                    "projects": {},
                }
            },
        }
        path.write_text(json.dumps(payload))
        before = (path.read_bytes(), path.stat().st_mtime_ns)
        if interface == "refresh":
            catalog.Catalog(root).refresh_inventory_export()
        elif interface == "api":
            with pytest.raises(catalog.CatalogError, match="(?i)catalog"):
                catalog.Catalog(root).regenerate_exports()
        else:
            result = run_process(
                [
                    sys.executable,
                    "-m",
                    "rst_code_example_pipeline.catalog",
                    "--build-dir",
                    str(root),
                    "--export",
                ]
            )

            assert result.returncode == 1
            assert "catalog" in result.stderr.lower()
            assert "Traceback" not in result.stdout + result.stderr

        assert (path.read_bytes(), path.stat().st_mtime_ns) == before
        assert set(state.iterdir()) == {path}
        assert source.read_text() == "Legacy source.\n"


# ---------------------------------------------------------------------------
# Saving check results without a catalog
# ---------------------------------------------------------------------------

class TestStandaloneCheckSession:
    def test_save_uses_metadata_parent_without_overwriting_caller_files(
        self, tmp_path, monkeypatch
    ):
        caller = tmp_path / "caller"
        caller.mkdir()
        sentinel = caller / constants.BLOCK_CHECKS_FILENAME
        sentinel.write_bytes(b"Unrelated caller evidence")
        _, metadata, block = _write_record(
            tmp_path / BUILD_NAME, tmp_path / LESSON_NAME
        )
        monkeypatch.chdir(caller)
        session = CheckSession(str(metadata))
        result = checks.BlockCheck(
            block.text_hash,
            block.text_hash_short,
            status_ok=True,
            fingerprint=None,
            checks={"SYNTAX": checks.CodeCheck(status_ok=True)},
        )
        session.save(result, None)

        assert Path.cwd() == caller
        assert sentinel.read_bytes() == b"Unrelated caller evidence"

        saved = metadata.parent / constants.BLOCK_CHECKS_FILENAME

        assert saved.is_file()

        loaded = session.load()

        assert loaded is not None
        assert loaded.status_ok is True
        assert loaded.timestamp == result.timestamp
        assert loaded.completed_checks == ["SYNTAX"]
        assert loaded.checks["SYNTAX"].timestamp == result.checks["SYNTAX"].timestamp


# ---------------------------------------------------------------------------
# Opening and reading the catalog
# ---------------------------------------------------------------------------

class TestCatalogReadOnly:
    def test_absent_construction_and_empty_queries_create_no_files(self, tmp_path):
        root = tmp_path / "not-created"
        store = catalog.Catalog(root)

        assert not store.exists
        assert store.sources() == ({}, {})
        assert store.sources([]) == ({}, {})
        assert store.source_names() == []
        assert store.records() == {}
        assert store.records(references=[]) == store.records(projects=[]) == {}
        assert (
            store.errors()
            == store.errors(references=[])
            == store.errors(projects=[])
            == {}
        )
        assert store.result("projects/Example/x/block_info.json") is None
        assert store.token("projects/Example/x/block_info.json") is None
        assert store.query_results() == []
        assert store.unverified("BUILD", "unknown") == []
        assert not root.exists()

    def test_noop_stale_snapshot_does_not_write_or_erase_another_save(
        self, tmp_path, monkeypatch
    ):
        store, source, _, _, _, _ = _published(tmp_path)
        stale = inventory.Inventory(store.root)
        current = inventory.Inventory(store.root)
        current.sources[str(source)]["complete"] = False
        current.save()
        before = (
            store.catalog_path.read_bytes(),
            store.catalog_path.stat().st_mtime_ns,
            store.path.read_bytes(),
            store.path.stat().st_mtime_ns,
        )
        monkeypatch.setattr(
            catalog.Catalog,
            "_export_inventory",
            lambda *args: pytest.fail("no-op save exported state"),
        )
        stale.save()

        assert (
            store.catalog_path.read_bytes(),
            store.catalog_path.stat().st_mtime_ns,
            store.path.read_bytes(),
            store.path.stat().st_mtime_ns,
        ) == before
        assert inventory.Inventory(store.root).sources[str(source)]["complete"] is False

    @pytest.mark.parametrize("damage", ["empty", "corrupt", "schema", "tables"])
    def test_existing_invalid_database_cannot_fall_back_to_valid_exports(
        self, tmp_path, damage
    ):
        store, _, _, _, _, _ = _published(tmp_path)
        exported = store.path.read_bytes()
        if damage in {"empty", "corrupt"}:
            store.catalog_path.write_bytes(
                b"" if damage == "empty" else b"not a SQLite database"
            )
        else:
            with sqlite3.connect(store.catalog_path) as connection:
                connection.execute(
                    "PRAGMA user_version=2"
                    if damage == "schema"
                    else "DROP TABLE phases"
                )

        broken = store.catalog_path.read_bytes()
        with pytest.raises(catalog.CatalogError):
            inventory.Inventory(store.root)

        assert store.catalog_path.read_bytes() == broken
        assert store.path.read_bytes() == exported

    @pytest.mark.parametrize("shape", ["directory", "dangling", "loop", "outside"])
    def test_unsafe_catalog_paths_preserve_external_evidence(self, tmp_path, shape):
        root = tmp_path / BUILD_NAME
        state = root / STATE_DIRECTORY
        state.mkdir(parents=True)
        path = state / CATALOG_FILENAME
        outside = tmp_path / "outside.sqlite3"
        outside.write_bytes(b"external database evidence")
        if shape == "directory":
            path.mkdir()
        elif shape == "dangling":
            path.symlink_to("missing")
        elif shape == "loop":
            path.symlink_to(path.name)
        else:
            path.symlink_to(outside)

        with pytest.raises(catalog.CatalogError):
            catalog.Catalog(root)

        assert outside.read_bytes() == b"external database evidence"
        assert not (state / LOCK_FILENAME).exists()


# ---------------------------------------------------------------------------
# Saving and validating check results
# ---------------------------------------------------------------------------

class TestCanonicalEvidence:
    def test_proof_version_report_survives_publication_and_export(self, tmp_path):
        store, _, reference, metadata, block = _stored(tmp_path)
        result = _evidence(block)
        driver = "GNATprove 16.1"
        report = driver + "\nWhy3 for gnatprove version 1.8.2\n/bin/z3: Z3 version 4.15.4"
        result["checks"]["PROVE"].update(version=driver, version_report=report)
        token = store.catalog.token(reference)
        assert token is not None
        store.catalog.publish(reference, result, token, result["fingerprint"])
        assert store.catalog.query_results(phase="PROVE", version=driver) == [
            {"reference": reference, "result": result}
        ]
        exported = checks.BlockCheck.from_json_file(str(metadata.with_name(constants.BLOCK_CHECKS_FILENAME)))
        assert exported and exported.checks["PROVE"].version_report == report

    @pytest.mark.parametrize("status", [False, True])
    def test_full_evidence_roundtrip_and_separate_process_reopen(
        self, tmp_path, status
    ):
        store, _, reference, _, _, result = _published(tmp_path, status)

        assert catalog.Catalog(store.root).result(reference) == result

        reopened = reopen_catalog("result", store.root, reference)

        assert reopened.returncode == 0, reopened.stdout + reopened.stderr
        assert json.loads(reopened.stdout) == result
        assert (
            json.loads(
                (store.root / reference)
                .with_name(constants.BLOCK_CHECKS_FILENAME)
                .read_text()
            )
            == result
        )

        summary = store.catalog.sources()[0][next(iter(store.sources))]["records"][
            reference
        ]["check"]

        assert summary["timestamp"] == result["timestamp"]
        assert summary["status_ok"] is status
        assert summary["last_successful"] == (
            {"timestamp": result["timestamp"], "fingerprint": result["fingerprint"]}
            if status
            else None
        )

    @pytest.mark.parametrize(
        "path,changed",
        [
            pytest.param((), [], id="mapping"),
            pytest.param(("text_hash",), 4, id="text"),
            pytest.param(("text_hash_short",), None, id="short"),
            pytest.param(("accumulated_text_hash",), 4, id="accumulated-text"),
            pytest.param(("accumulated_text_hash_short",), [], id="accumulated-short"),
            pytest.param(("status_ok",), 1, id="status"),
            pytest.param(("timestamp",), True, id="boolean-time"),
            pytest.param(("timestamp",), -1, id="negative-time"),
            pytest.param(("timestamp",), 10**400, id="huge-time"),
            pytest.param(("timestamp",), float("inf"), id="infinite-time"),
            pytest.param(("fingerprint",), {}, id="identity"),
            pytest.param(("checks",), [], id="checks"),
            pytest.param(("completed_checks",), [False], id="completed"),
            pytest.param(("invented",), True, id="extra"),
        ],
    )
    def test_invalid_top_level_evidence_is_rejected_without_publication(
        self, tmp_path, path, changed
    ):
        store, _, reference, _, _, original = _published(tmp_path)
        value = replace_field(copy.deepcopy(original), path, changed)
        before = store.catalog_path.read_bytes()

        with pytest.raises(catalog.CatalogError):
            catalog.validate_result(value)

        assert store.catalog_path.read_bytes() == before
        assert store.catalog.result(reference) == original

    @pytest.mark.parametrize(
        "path,changed",
        [
            pytest.param(("checks", False), {}, id="name"),
            pytest.param(("checks", "BUILD"), [], id="mapping"),
            pytest.param(("checks", "BUILD", "timestamp"), True, id="boolean-time"),
            pytest.param(("checks", "BUILD", "timestamp"), 10**400, id="huge-time"),
            pytest.param(("checks", "BUILD", "timestamp"), float("nan"), id="nan-time"),
            pytest.param(("checks", "BUILD", "status_ok"), "true", id="status"),
            pytest.param(("checks", "BUILD", "returncode"), True, id="returncode"),
            pytest.param(("checks", "BUILD", "version"), [], id="version"),
            pytest.param(("checks", "PROVE", "version_report"), [], id="proof-report-type"),
            pytest.param(("checks", "BUILD", "version_report"), "report", id="proof-report-phase"),
            pytest.param(("checks", "BUILD", "cmdline"), {}, id="command"),
            pytest.param(("checks", "BUILD", "logfile"), 1, id="log"),
            pytest.param(("checks", "BUILD", "invented"), "value", id="extra"),
        ],
    )
    def test_invalid_phase_fields_are_rejected(self, tmp_path, path, changed):
        _, _, block = _write_record(
            tmp_path / BUILD_NAME, tmp_path / SOURCE_DOCUMENT_NAME
        )
        value = replace_field(_evidence(block), path, changed)

        with pytest.raises(catalog.CatalogError):
            catalog.validate_result(value)

    @pytest.mark.parametrize(
        "field",
        ["timestamp", "phase_time", "completed_checks", "returncode", "identity"],
    )
    def test_raw_legacy_import_does_not_invent_missing_evidence(
        self, tmp_path, monkeypatch, field
    ):
        root, source = tmp_path / BUILD_NAME, tmp_path / SOURCE_DOCUMENT_NAME
        source.write_text("Legacy input.\n")
        reference, metadata, block = _write_record(root, source)
        record = inventory.Inventory(root).record(reference, str(source))
        entries = {
            str(source): {
                "source_hash": None,
                "complete": False,
                "records": {reference: record},
                "projects": inventory.project_fingerprints({reference: record}),
            }
        }
        result = _evidence(block)
        if field == "phase_time":
            del result["checks"]["BUILD"]["timestamp"]
        elif field == "returncode":
            del result["checks"]["BUILD"]["returncode"]
        elif field == "identity":
            result["fingerprint"] = "legacy"
        else:
            del result[field]

        before = copy.deepcopy(result)
        state = root / STATE_DIRECTORY
        state.mkdir()
        (state / INVENTORY_FILENAME).write_text(
            json.dumps({"schema": 1, "sources": entries})
        )
        metadata.with_name(constants.BLOCK_CHECKS_FILENAME).write_text(
            json.dumps(result)
        )
        legacy = inventory.Inventory(root)
        with monkeypatch.context() as patch:
            patch.setattr(
                checks,
                "BlockCheck",
                lambda **kwargs: pytest.fail(
                    "legacy import constructed default evidence"
                ),
            )
            legacy.adopt_legacy()

        store = legacy.catalog

        assert store.result(reference) == before

        store.regenerate_exports()

        assert (
            json.loads(metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_text())
            == before
        )

        if field in {"timestamp", "phase_time"}:
            assert inventory.CheckSession(str(metadata)).load() is None

        if field == "timestamp":
            assert store.query_results(before=0) == [
                {"reference": reference, "result": before}
            ]

    @pytest.mark.parametrize("damage", ["missing", "malformed", "contradictory"])
    def test_export_contents_cannot_override_canonical_result_or_inventory(
        self, tmp_path, damage
    ):
        store, source, reference, metadata, _, result = _published(tmp_path)
        canonical = store.catalog.sources()[0]
        exported_result = metadata.with_name(constants.BLOCK_CHECKS_FILENAME)
        if damage == "missing":
            store.path.unlink()
            exported_result.unlink()
        elif damage == "malformed":
            store.path.write_text("{")
            exported_result.write_text("[")
        else:
            store.path.write_text('{"schema":1,"sources":{}}')
            contradictory = dict(result, status_ok=False)
            exported_result.write_text(json.dumps(contradictory))

        assert inventory.Inventory(store.root).sources == canonical

        loaded = inventory.CheckSession(str(metadata)).load()

        assert loaded is not None
        assert loaded.status_ok is True
        assert loaded.timestamp == result["timestamp"]
        assert store.catalog.result(reference) == result
        assert str(source) in canonical

        store.catalog.regenerate_exports()

        assert json.loads(store.path.read_text())["sources"] == canonical
        assert json.loads(exported_result.read_text()) == result

    def test_explicit_json_serializers_remain_independent_of_catalog(self, tmp_path):
        store, _, reference, metadata, _, result = _published(tmp_path)
        path = metadata.with_name(constants.BLOCK_CHECKS_FILENAME)
        path.write_text(json.dumps(dict(result, status_ok=False)))
        before = (
            store.catalog_path.read_bytes(),
            store.catalog_path.stat().st_mtime_ns,
        )
        explicit = checks.BlockCheck.from_json_file(str(path))

        assert explicit is not None
        assert explicit.status_ok is False

        target = tmp_path / "explicit-result.json"
        explicit.to_json_file(str(target))

        assert json.loads(target.read_text())["status_ok"] is False
        assert store.catalog.result(reference) == result
        assert (
            store.catalog_path.read_bytes(),
            store.catalog_path.stat().st_mtime_ns,
        ) == before


# ---------------------------------------------------------------------------
# Querying current sources and check results
# ---------------------------------------------------------------------------

class TestCatalogQueries:
    def test_filesystem_bytes_survive_source_and_reference_keys_and_new_process_reopen(
        self, tmp_path
    ):
        root = tmp_path / BUILD_NAME
        source = tmp_path / os.fsdecode(b"lesson-\xff.rst")
        source.write_text("Filesystem input.\n")
        _, metadata, block = _write_record(root, source)
        destination = metadata.parent.with_name(
            metadata.parent.name + os.fsdecode(b"-\xfe")
        )
        metadata.parent.rename(destination)
        metadata = destination / metadata.name
        reference = metadata.relative_to(root).as_posix()
        store = inventory.Inventory(root)
        store.replace_source(
            str(source), inventory.digest(source.read_bytes()), [reference], True
        )
        token = store.catalog.token(reference)

        assert token is not None

        result = _evidence(block)
        store.catalog.publish(reference, result, token, result["fingerprint"])

        assert store.catalog.source_names() == [str(source)]
        assert list(store.catalog.sources([str(source)])[0]) == [str(source)]
        assert list(store.catalog.records(references=[reference])) == [reference]

        reopened = reopen_catalog("filesystem", root, reference)

        assert reopened.returncode == 0, reopened.stdout + reopened.stderr

        names, records, evidence = json.loads(reopened.stdout)

        assert names == [str(source)]
        assert records == store.catalog.records(references=[reference])
        assert evidence == result

    def test_source_reference_project_and_error_filters_are_literal_and_current(
        self, tmp_path
    ):
        store, values = _several_sources(tmp_path)
        first, child, unrelated = values

        assert store.catalog.source_names() == sorted(str(row.source) for row in values)

        selected, generations = store.catalog.sources(
            [str(child.source), str(child.source)]
        )

        assert list(selected) == [str(child.source)]
        assert list(generations) == [str(child.source)]
        assert set(
            store.catalog.records(references=[child.reference, child.reference])
        ) == {child.reference}
        assert set(store.catalog.records(projects=[PROJECT_NAME])) == {
            first.reference,
            child.reference,
        }
        assert set(store.catalog.records(projects=[UNRELATED_PROJECT])) == {
            unrelated.reference
        }
        assert store.catalog.records(projects=["Example' OR 1=1 --"]) == {}
        assert (
            store.catalog.records(references=["projects/Unknown/x/block_info.json"])
            == {}
        )
        assert store.catalog.records(references=[]) == {}

        with sqlite3.connect(store.catalog_path) as connection:
            connection.execute(
                "INSERT INTO discovery_errors VALUES (?,?)",
                (os.fsencode(first.reference), b"first error"),
            )
            connection.execute(
                "INSERT INTO discovery_errors VALUES (?,?)",
                (os.fsencode(unrelated.reference), b"other error"),
            )

        assert store.catalog.errors(references=[first.reference]) == {
            first.reference: "first error"
        }
        assert store.catalog.errors(projects=[PROJECT_NAME]) == {
            first.reference: "first error"
        }
        assert set(store.catalog.errors()) == {first.reference, unrelated.reference}
        assert store.catalog.errors(projects=[]) == {}

    def test_result_status_phase_version_age_and_unverified_filters(self, tmp_path):
        store, values = _several_sources(tmp_path)
        first, failed, unchecked = values

        assert [
            row["reference"] for row in store.catalog.query_results(status_ok=True)
        ] == [first.reference]
        assert [
            row["reference"] for row in store.catalog.query_results(status_ok=False)
        ] == [failed.reference]
        assert [
            row["reference"]
            for row in store.catalog.query_results(phase="BUILD", version=BUILD_VERSION)
        ] == [first.reference]
        assert [
            row["reference"]
            for row in store.catalog.query_results(version=ALTERNATE_VERSION)
        ] == [failed.reference]
        assert [
            row["reference"] for row in store.catalog.query_results(before=150)
        ] == [first.reference]
        assert store.catalog.query_results(phase="UNKNOWN") == []
        assert store.catalog.query_results(before=123.5) == []
        assert store.catalog.unverified("BUILD", BUILD_VERSION) == sorted(
            [failed.reference, unchecked.reference]
        )
        assert store.catalog.unverified("RUN", "fixture RUN") == [unchecked.reference]
        assert [
            row["result"] for row in store.catalog.query_results(status_ok=False)
        ] == [failed.result]

    @pytest.mark.parametrize(
        "query", ["source", "reference", "status", "phase_version", "version", "before"]
    )
    @pytest.mark.parametrize(
        "sql_spelling", ["original", "lowercase", "indented_lowercase"]
    )
    def test_actual_selected_queries_use_indexes_without_full_payload_scans(
        self, tmp_path, monkeypatch, query, sql_spelling
    ):
        store, values = _several_sources(tmp_path)
        recorded = []
        original = sqlite3.connect

        class TracedConnection(sqlite3.Connection):
            def execute(self, statement, parameters=(), /):
                if sql_spelling != "original":
                    keyword = "select" if sql_spelling == "lowercase" else " \n\tselect"
                    statement = re.sub(
                        r"^\s*select\b", keyword, statement, flags=re.IGNORECASE
                    )

                is_select = re.match(r"^\s*select\b", statement, re.IGNORECASE)
                schema_probe = re.search(r"\blimit\s+0\b", statement, re.IGNORECASE)
                if is_select and not schema_probe:
                    recorded.append((statement, parameters))

                return super().execute(statement, parameters)

        monkeypatch.setattr(
            catalog.sqlite3,
            "connect",
            lambda *args, **kwargs: original(*args, factory=TracedConnection, **kwargs),
        )
        if query == "source":
            assert set(store.catalog.sources([str(values[0].source)])[0]) == {
                str(values[0].source)
            }
        elif query == "reference":
            assert set(store.catalog.records(references=[values[0].reference])) == {
                values[0].reference
            }
        elif query == "status":
            assert len(store.catalog.query_results(status_ok=True)) == 1
        elif query == "phase_version":
            assert (
                len(store.catalog.query_results(phase="BUILD", version=BUILD_VERSION))
                == 1
            )
        elif query == "version":
            assert len(store.catalog.query_results(version=BUILD_VERSION)) == 1
        else:
            assert len(store.catalog.query_results(before=150)) == 1

        assert len(recorded) == 1, recorded

        statement, parameters = recorded[0]
        with original(store.catalog_path) as connection:
            plan = [
                row[3]
                for row in connection.execute(
                    "EXPLAIN QUERY PLAN " + statement, parameters
                )
            ]

        assert any("SEARCH" in detail and "INDEX" in detail for detail in plan), plan
        assert not any(
            "SCAN sources" in detail
            or "SCAN records" in detail
            or "SCAN results" in detail
            or "SCAN p" in detail
            or "SCAN e" in detail
            for detail in plan
        ), plan

    def test_scoped_source_reads_do_not_decode_unrelated_payloads(
        self, tmp_path, monkeypatch
    ):
        store, values = _several_sources(tmp_path)
        with sqlite3.connect(store.catalog_path) as connection:
            connection.execute(
                "UPDATE sources SET payload='{' WHERE source=?",
                (os.fsencode(str(values[-1].source)),),
            )

        monkeypatch.setattr(
            Path,
            "rglob",
            lambda *args: pytest.fail("catalog source read scanned output tree"),
        )
        loaded = inventory.Inventory(store.root, source_names=[str(values[0].source)])

        assert set(loaded.sources) == {str(values[0].source)}
        assert inventory.Inventory(store.root, source_names=[]).sources == {}

        with pytest.raises(catalog.CatalogError):
            inventory.Inventory(store.root)


# ---------------------------------------------------------------------------
# Applying and rolling back catalog changes
# ---------------------------------------------------------------------------

class TestCatalogTransactions:
    @pytest.mark.parametrize("order", [(0, 1), (1, 0)])
    def test_nested_deltas_preserve_independent_sources_in_both_save_orders(
        self, tmp_path, order
    ):
        store, values = _several_sources(tmp_path)
        snapshots = [inventory.Inventory(store.root) for _ in range(2)]
        for index, snapshot in enumerate(snapshots):
            snapshot.sources[str(values[index].source)]["complete"] = False

        for index in order:
            snapshots[index].save()

        current = inventory.Inventory(store.root)

        assert all(
            current.sources[str(values[index].source)]["complete"] is False
            for index in range(2)
        )
        assert (
            current.sources[str(values[2].source)]
            == store.catalog.sources([str(values[2].source)])[0][str(values[2].source)]
        )

    def test_same_source_conflict_requires_reload_before_intentional_update(
        self, tmp_path
    ):
        store, source, _, _, _, _ = _published(tmp_path)
        first, stale = inventory.Inventory(store.root), inventory.Inventory(store.root)
        first.sources[str(source)]["complete"] = False
        first.save()
        stale.sources[str(source)]["source_hash"] = "d" * 128
        with pytest.raises(catalog.ConflictError, match="reload"):
            stale.save()

        reloaded = inventory.Inventory(store.root)

        assert reloaded.sources[str(source)]["complete"] is False

        reloaded.sources[str(source)]["source_hash"] = "d" * 128
        reloaded.save()

        assert (
            inventory.Inventory(store.root).sources[str(source)]["source_hash"] == "d" * 128
        )

    def test_failed_multisource_transaction_rolls_back_every_prior_row(
        self, tmp_path, monkeypatch
    ):
        store, values = _several_sources(tmp_path)
        before, generations = store.catalog.sources()
        outcomes = store.catalog.query_results()
        snapshot = inventory.Inventory(store.root)
        for row in values[:2]:
            snapshot.sources[str(row.source)]["complete"] = False

        original = catalog.Catalog._source
        reached = []

        def fail_second(self, connection, source, entry, generation):
            reached.append(source)
            original(self, connection, source, entry, generation)
            if len(reached) == 2:
                raise OSError("second source publication denied")

        monkeypatch.setattr(catalog.Catalog, "_source", fail_second)
        with pytest.raises(
            catalog.CatalogError, match="second source publication denied"
        ):
            snapshot.save()

        assert len(reached) == 2
        assert catalog.Catalog(store.root).sources() == (before, generations)
        assert store.catalog.query_results() == outcomes

    @pytest.mark.parametrize("change", ["replace", "invalidate", "delete", "metadata"])
    def test_late_result_cannot_attach_to_replaced_or_removed_occurrence(
        self, tmp_path, change
    ):
        store, source, reference, metadata, block, result = _published(tmp_path)
        token = store.catalog.token(reference)

        assert token is not None

        if change == "replace":
            (metadata.parent / SOURCE_NAME).write_text("int main(void) { return 1; }\n")
            store.replace_source(
                str(source), inventory.digest(source.read_bytes()), [reference], True
            )
        elif change == "invalidate":
            store.invalidate_source(str(source))
        elif change == "delete":
            store.remove_source(str(source))
        else:
            metadata.write_bytes(metadata.read_bytes() + b"\n")

        before = store.catalog.sources()
        with pytest.raises(catalog.ConflictError):
            store.catalog.publish(reference, result, token, result["fingerprint"])

        assert store.catalog.sources() == before

        if change in {"invalidate", "delete"}:
            assert store.catalog.result(reference) is None

        if change == "delete":
            assert not metadata.parent.exists()
            assert str(source) not in store.catalog.source_names()

    def test_summary_only_publication_keeps_generation_and_conflicts_with_stale_summary_edit(
        self, tmp_path
    ):
        store, source, reference, _, _, result = _published(tmp_path)
        stale = inventory.Inventory(store.root)
        token = store.catalog.token(reference)

        assert token is not None

        changed = dict(result, timestamp=500.0, status_ok=False)
        store.catalog.publish(reference, changed, token, changed["fingerprint"])

        assert store.catalog.token(reference) == token

        stale.sources[str(source)]["records"][reference]["check"]["timestamp"] = 700.0
        with pytest.raises(catalog.ConflictError, match="summary changed"):
            stale.save()

        assert store.catalog.result(reference) == changed


# ---------------------------------------------------------------------------
# Write permissions and discovery of recorded blocks
# ---------------------------------------------------------------------------

class TestCatalogPermissionsAndMembership:
    @pytest.mark.parametrize("target", ["database", "directory", "lock"])
    def test_denied_write_does_not_promote_exports_or_change_committed_state(
        self, tmp_path, target
    ):
        assert (
            os.geteuid() != 0
        ), "permission denial requires an unprivileged test process"

        store, source, _, _, _, _ = _published(tmp_path)
        before = store.catalog.sources()
        exported = store.path.read_bytes()
        path = {
            "database": store.catalog_path,
            "directory": store.catalog_path.parent,
            "lock": store.catalog_path.with_name(LOCK_FILENAME),
        }[target]
        original_mode = stat.S_IMODE(path.stat().st_mode)
        path.chmod(0o500 if target == "directory" else 0o400)
        try:
            assert catalog.Catalog(store.root).sources() == before

            changed = inventory.Inventory(store.root)
            changed.sources[str(source)]["complete"] = False
            with pytest.raises((catalog.CatalogError, OSError)):
                changed.save()

            assert store.path.read_bytes() == exported
            assert store.catalog.sources() == before
        finally:
            path.chmod(original_mode)

    def test_current_discovery_does_not_scan_or_adopt_unowned_physical_records(
        self, tmp_path, monkeypatch, capsys
    ):
        monkeypatch.chdir(tmp_path)
        store, source, reference, _, _, _ = _published(tmp_path)
        orphan, path, _ = _write_record(
            store.root, tmp_path / "orphan.rst", project="Orphan"
        )
        before = path.read_bytes()
        monkeypatch.setattr(
            Path,
            "rglob",
            lambda *args: pytest.fail("canonical discovery scanned output records"),
        )
        skipped = []
        projects = check_projects.get_projects(str(store.root), skipped=skipped)

        assert set(projects) == {PROJECT_NAME}
        assert skipped == []
        assert projects[PROJECT_NAME][0][1] == str(store.root / reference)

        selection = store.root / "orphan-selection.json"
        ep.ProjectsList(
            {"Orphan": True}, records={str(tmp_path / "orphan.rst"): [orphan]}
        ).to_json_file(str(selection))

        assert (
            check_projects.get_projects(
                str(store.root), str(selection), skipped=skipped
            )
            == {}
        )
        assert skipped == [str(path)]
        assert "not current in catalog" in capsys.readouterr().out
        assert path.read_bytes() == before
        assert store.catalog.source_names() == [str(source)]


# ---------------------------------------------------------------------------
# Reusing saved results without changing their evidence
# ---------------------------------------------------------------------------

class TestRawWarmPublication:
    @pytest.mark.parametrize(
        "phase,field",
        [("BUILD", "cmdline"), ("BUILD", "version"), ("RUN", "returncode")],
    )
    def test_warm_publication_preserves_raw_optional_fields_and_database_bytes(
        self, tmp_path, monkeypatch, phase, field
    ):
        store, _, reference, metadata, block, result = _published(tmp_path)
        for name in ("build.log", "run.log", "prove.log"):
            (metadata.parent / name).write_text("Fixture tool evidence.\n")

        result["completed_checks"] = sorted(result["checks"])
        del result["checks"][phase][field]
        legacy_store(inventory.Inventory(store.root))
        metadata.with_name(constants.BLOCK_CHECKS_FILENAME).write_text(
            json.dumps(result)
        )
        legacy = inventory.Inventory(store.root)
        legacy.adopt_legacy()
        session = inventory.CheckSession(str(metadata))
        loaded = session.load()
        monkeypatch.chdir(metadata.parent)

        assert loaded is not None
        assert cache.can_reuse(loaded, result["fingerprint"], block)

        before = (
            legacy.catalog_path.read_bytes(),
            legacy.catalog_path.stat().st_mtime_ns,
            legacy.path.read_bytes(),
            legacy.path.stat().st_mtime_ns,
            metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_bytes(),
            metadata.with_name(constants.BLOCK_CHECKS_FILENAME).stat().st_mtime_ns,
        )

        assert legacy.catalog.result(reference) == result

        session.save(loaded, result["fingerprint"], reused=True)

        assert legacy.catalog.result(reference) == result
        assert (
            legacy.catalog_path.read_bytes(),
            legacy.catalog_path.stat().st_mtime_ns,
            legacy.path.read_bytes(),
            legacy.path.stat().st_mtime_ns,
            metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_bytes(),
            metadata.with_name(constants.BLOCK_CHECKS_FILENAME).stat().st_mtime_ns,
        ) == before

    @pytest.mark.parametrize("retire", ["replace", "delete"])
    def test_reused_session_still_rejects_retired_owner(self, tmp_path, retire):
        store, source, reference, metadata, _, result = _published(tmp_path)
        session = inventory.CheckSession(str(metadata))
        loaded = session.load()

        assert loaded is not None

        if retire == "replace":
            (metadata.parent / SOURCE_NAME).write_text("int main(void) { return 1; }\n")
            store.replace_source(
                str(source), inventory.digest(source.read_bytes()), [reference], True
            )
        else:
            store.remove_source(str(source))

        before = store.catalog.sources()
        with pytest.raises(catalog.ConflictError):
            session.save(loaded, result["fingerprint"], reused=True)

        assert store.catalog.sources() == before
        assert store.catalog.result(reference) is None


# ---------------------------------------------------------------------------
# Validating the identity of new check results
# ---------------------------------------------------------------------------

class TestFreshPublicationIdentity:
    @pytest.mark.parametrize("damage", ["missing record", "wrong metadata hash"])
    def test_inconsistent_source_record_preserves_the_published_result(self, tmp_path, damage):
        state, source, reference, metadata, block, previous = _published(tmp_path)
        store = state.catalog
        token = store.token(reference)
        assert token is not None
        sources, _ = store.sources()
        entry = sources[str(source)]
        if damage == "missing record":
            del entry["records"][reference]
        else:
            entry["records"][reference]["metadata_hash"] = inventory.digest(b"other metadata")
        with store._connection(writable=True) as connection:
            connection.execute(
                "UPDATE sources SET payload=? WHERE source=?",
                (json.dumps(entry), os.fsencode(source)),
            )

        exports = (state.path, metadata.with_name(constants.BLOCK_CHECKS_FILENAME))
        before = [path.read_bytes() for path in exports]
        result = _evidence(block, status=False, timestamp=previous["timestamp"] + 1)
        with pytest.raises(catalog.CatalogError, match="Missing checking record in source entry"):
            store.publish(reference, result, token, result["fingerprint"])

        assert store.result(reference) == previous
        assert store.token(reference) == token
        assert store.sources()[0] == sources
        assert [path.read_bytes() for path in exports] == before

    @pytest.mark.parametrize(
        "identity", ["legacy", "f" * 64, "F" * 128, "f" * 127, "f" * 129, "g" * 128]
    )
    def test_fresh_invalid_fingerprint_is_rejected_before_any_committed_change(
        self, tmp_path, identity
    ):
        store, _, reference, metadata, _, original = _published(tmp_path)
        token = store.catalog.token(reference)

        assert token is not None

        result = dict(original, timestamp=800.0, fingerprint=identity)
        before = (
            store.catalog.sources(),
            store.catalog.result(reference),
            store.catalog_path.read_bytes(),
            store.path.read_bytes(),
            metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_bytes(),
        )
        with pytest.raises(catalog.CatalogError):
            store.catalog.publish(reference, result, token, identity)

        assert (
            store.catalog.sources(),
            store.catalog.result(reference),
            store.catalog_path.read_bytes(),
            store.path.read_bytes(),
            metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_bytes(),
        ) == before

    @pytest.mark.parametrize("identity", [None, "f" * 128])
    def test_fresh_known_or_explicitly_unknown_identity_keeps_inventory_readable(
        self, tmp_path, identity
    ):
        store, source, reference, _, _, original = _published(tmp_path)
        token = store.catalog.token(reference)

        assert token is not None

        result = dict(original, timestamp=800.0, fingerprint=identity)
        store.catalog.publish(reference, result, token, identity)

        assert (
            inventory.Inventory(store.root).sources[str(source)]["records"][reference][
                "check"
            ]["fingerprint"]
            == identity
        )
        assert store.catalog.result(reference) == result


# ---------------------------------------------------------------------------
# Recovering from failed catalog initialization
# ---------------------------------------------------------------------------

class TestFirstInitialization:
    def test_temporary_cleanup_warning_preserves_the_initialization_error(
        self, tmp_path, monkeypatch, capsys
    ):
        store = catalog.Catalog(tmp_path)
        pending = []
        unlink = Path.unlink

        def deny_install(source, destination):
            assert destination == store.path
            pending.append(Path(source))
            raise PermissionError("catalog install denied")

        def deny_pending_cleanup(path, **kwargs):
            if path in pending:
                raise PermissionError("temporary cleanup denied")
            return unlink(path, **kwargs)

        monkeypatch.setattr(catalog.os, "replace", deny_install)
        monkeypatch.setattr(Path, "unlink", deny_pending_cleanup)
        with pytest.raises(catalog.CatalogError, match="catalog install denied"):
            store.initialize({})

        leftover, = pending
        warning = capsys.readouterr().out
        assert f"{leftover}: Catalog temporary was not removed: temporary cleanup denied" in warning
        assert leftover.is_file()
        assert not store.exists

    @pytest.mark.parametrize("failure", ["schema", "result", "replace"])
    def test_initialization_failure_does_not_publish_partial_database_or_overwrite_legacy(
        self, tmp_path, monkeypatch, failure
    ):
        root, source = tmp_path / BUILD_NAME, tmp_path / LESSON_NAME
        source.write_text("Legacy source.\n")
        reference, metadata, block = _write_record(root, source)
        record = inventory.Inventory(root).record(reference, str(source))
        entry = {
            "source_hash": None,
            "complete": False,
            "records": {reference: record},
            "projects": inventory.project_fingerprints({reference: record}),
        }
        state = root / STATE_DIRECTORY
        state.mkdir()
        exported = state / INVENTORY_FILENAME
        exported.write_text(json.dumps({"schema": 1, "sources": {str(source): entry}}))
        previous = (exported.read_bytes(), exported.stat().st_mtime_ns)
        result = _evidence(block)
        store = catalog.Catalog(root)
        reached = []
        with monkeypatch.context() as patch:
            if failure == "replace":

                def denied(source_path, destination):
                    assert destination == store.path

                    reached.append(destination)
                    raise OSError("initial database installation denied")

                patch.setattr(catalog.os, "replace", denied)
            else:
                name = "_schema" if failure == "schema" else "_result"
                original = getattr(catalog.Catalog, name)

                def denied_method(self, *arguments):
                    reached.append(name)
                    original(self, *arguments)
                    raise sqlite3.OperationalError("initial transaction denied")

                patch.setattr(catalog.Catalog, name, denied_method)

            with pytest.raises(catalog.CatalogError, match="denied"):
                store.initialize({str(source): entry}, {reference: result})

        assert len(reached) == 1
        assert not store.path.exists()
        assert list(state.glob(".catalog-*.sqlite3*")) == []
        assert (exported.read_bytes(), exported.stat().st_mtime_ns) == previous
        assert metadata.is_file()

        store.initialize({str(source): entry}, {reference: result})

        assert store.sources()[0] == {str(source): entry}
        assert store.result(reference) == result

        before = (
            store.path.read_bytes(),
            store.path.stat().st_mtime_ns,
            exported.read_bytes(),
        )
        store.initialize({})

        assert (
            store.path.read_bytes(),
            store.path.stat().st_mtime_ns,
            exported.read_bytes(),
        ) == before


# ---------------------------------------------------------------------------
# Rejecting stale or altered results claimed for reuse
# ---------------------------------------------------------------------------

class TestConditionalWarmEvidence:
    @pytest.mark.parametrize(
        "mutation",
        [
            "unloaded",
            "status",
            "identity",
            "phase_status",
            "phase_command",
            "phase_outcome",
            "inventory",
        ],
    )
    def test_purported_reuse_requires_unchanged_evidence_loaded_by_that_session(
        self, tmp_path, mutation
    ):
        store, _, reference, metadata, _, original = _published(tmp_path)
        session = inventory.CheckSession(str(metadata))
        if mutation == "unloaded":
            loaded = checks.BlockCheck(**original)
        else:
            loaded = session.load()

            assert loaded is not None

            if mutation == "status":
                loaded.status_ok = False
            elif mutation == "identity":
                loaded.fingerprint = "d" * 128
            elif mutation == "phase_status":
                vars(loaded.checks["SYNTAX"])["status_ok"] = 1
            elif mutation == "phase_command":
                loaded.checks["BUILD"].cmdline = "different command"
            elif mutation == "phase_outcome":
                loaded.checks["RUN"].returncode = False
            else:
                loaded.completed_checks = []

        before = (
            store.catalog.sources(),
            store.catalog.result(reference),
            store.catalog_path.read_bytes(),
            store.catalog_path.stat().st_mtime_ns,
            store.path.read_bytes(),
        )
        with pytest.raises(catalog.CatalogError):
            session.save(loaded, original["fingerprint"], reused=True)

        assert (
            store.catalog.sources(),
            store.catalog.result(reference),
            store.catalog_path.read_bytes(),
            store.catalog_path.stat().st_mtime_ns,
            store.path.read_bytes(),
        ) == before

    @pytest.mark.parametrize("change", ["newer", "deleted"])
    def test_same_owner_newer_or_deleted_evidence_cannot_be_regressed_by_warm_snapshot(
        self, tmp_path, change
    ):
        store, _, reference, metadata, _, original = _published(tmp_path)
        session = inventory.CheckSession(str(metadata))
        loaded = session.load()

        assert loaded is not None

        token = store.catalog.token(reference)

        assert token is not None

        if change == "newer":
            fresh = dict(original, timestamp=900.0, status_ok=False)
            store.catalog.publish(reference, fresh, token, fresh["fingerprint"])
        else:
            with store.catalog._connection(writable=True) as connection:
                connection.execute(
                    "DELETE FROM results WHERE reference=?", (reference.encode(),)
                )

        assert store.catalog.token(reference) == token

        before = (
            store.catalog.sources(),
            store.catalog.result(reference),
            store.catalog_path.read_bytes(),
            store.path.read_bytes(),
            metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_bytes(),
        )
        with pytest.raises(catalog.ConflictError):
            session.save(loaded, original["fingerprint"], reused=True)

        assert (
            store.catalog.sources(),
            store.catalog.result(reference),
            store.catalog_path.read_bytes(),
            store.path.read_bytes(),
            metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_bytes(),
        ) == before

    @pytest.mark.parametrize("expectation", ["matching", "different", "malformed"])
    def test_direct_expected_result_validates_shape_and_exact_published_payload(
        self, tmp_path, expectation
    ):
        store, _, reference, _, _, result = _published(tmp_path)
        token = store.catalog.token(reference)

        assert token is not None

        expected: Any = copy.deepcopy(result)
        if expectation == "different":
            expected["timestamp"] = 900.0
        elif expectation == "malformed":
            expected = []

        before = (
            store.catalog_path.read_bytes(),
            store.catalog_path.stat().st_mtime_ns,
            store.path.read_bytes(),
            store.catalog.result(reference),
        )
        if expectation == "matching":
            store.catalog.publish(
                reference,
                result,
                token,
                result["fingerprint"],
                expected_result=expected,
            )
        else:
            with pytest.raises(catalog.CatalogError):
                store.catalog.publish(
                    reference,
                    result,
                    token,
                    result["fingerprint"],
                    expected_result=expected,
                )

        assert (
            store.catalog_path.read_bytes(),
            store.catalog_path.stat().st_mtime_ns,
            store.path.read_bytes(),
            store.catalog.result(reference),
        ) == before


# ---------------------------------------------------------------------------
# Importing legacy source and checking records
# ---------------------------------------------------------------------------

class TestLegacyMigrationBoundaries:
    @pytest.mark.parametrize("invalid_name", [False, True])
    def test_missing_materialized_sources_are_incomplete_without_invented_files_or_checks(
        self, tmp_path, invalid_name
    ):
        root, source = tmp_path / BUILD_NAME, tmp_path / LESSON_NAME
        source.write_text("Legacy source.\n")
        reference, metadata, block = _write_record(root, source)
        (metadata.parent / SOURCE_NAME).unlink()
        if invalid_name:
            block.source_files.append("../outside.c")
            block.to_json_file(str(metadata))

        before = metadata.read_bytes()
        store = inventory.Inventory(root)
        store.adopt_legacy()

        assert metadata.read_bytes() == before

        if invalid_name:
            assert store.catalog.records() == {}
            assert "Invalid legacy source filename" in store.catalog.errors()[reference]
        else:
            entry = store.catalog.sources()[0][str(source)]
            record = entry["records"][reference]

            assert entry["source_hash"] is None
            assert entry["complete"] is False
            assert record["files"] == {
                name: inventory.digest((metadata.parent / name).read_bytes())
                for name in ("example.gpr", "gnat.adc")
            }
            assert record["check"] is None
            assert store.catalog.result(reference) is None
            assert blocks.CodeBlock(**record["block"]).source_files == [SOURCE_NAME]

        assert not (root / "projects/Example/outside.c").exists()

    @pytest.mark.parametrize("damage", ["metadata", "malformed_json", "invalid_result"])
    def test_unverifiable_legacy_checking_evidence_is_not_promoted(
        self, tmp_path, capsys, damage
    ):
        store, _, reference, metadata, block, _ = _published(tmp_path)
        legacy_store(inventory.Inventory(store.root))
        exported = metadata.with_name(constants.BLOCK_CHECKS_FILENAME)
        if damage == "metadata":
            metadata.write_bytes(metadata.read_bytes() + b"\n")
        elif damage == "malformed_json":
            exported.write_text("{")
        else:
            exported.write_text(json.dumps(dict(_evidence(block), status_ok="success")))

        before = exported.read_bytes()
        adopted = inventory.Inventory(store.root)
        adopted.adopt_legacy()

        assert adopted.catalog.result(reference) is None
        assert reference in adopted.catalog.records()
        assert exported.read_bytes() == before

        if damage == "metadata":
            with pytest.raises(catalog.ConflictError, match="metadata"):
                inventory.CheckSession(str(metadata))
        else:
            assert (
                "Legacy checking evidence was not imported" in capsys.readouterr().out
            )


# ---------------------------------------------------------------------------
# Reporting catalog access and validation failures
# ---------------------------------------------------------------------------

class TestCatalogFailureBoundaries:
    @pytest.mark.parametrize("location", ["root", "state", "root_stat"])
    def test_invalid_build_or_state_location_fails_without_creating_a_catalog(
        self, tmp_path, monkeypatch, location
    ):
        root = tmp_path / BUILD_NAME
        if location == "root":
            root.write_bytes(b"retained non-directory")
        else:
            root.mkdir()
            if location == "state":
                (root / STATE_DIRECTORY).write_bytes(b"retained non-directory")
            else:
                original = Path.stat

                def denied(path, *args, **kwargs):
                    if path == root:
                        raise PermissionError("build directory stat denied")

                    return original(path, *args, **kwargs)

                monkeypatch.setattr(Path, "stat", denied)

        with pytest.raises(catalog.CatalogError, match="directory"):
            catalog.Catalog(root)

        if location == "root":
            assert root.read_bytes() == b"retained non-directory"
        elif location == "state":
            assert (root / STATE_DIRECTORY).read_bytes() == b"retained non-directory"

    def test_connection_open_failure_is_visible_and_leaves_existing_authority_unchanged(
        self, tmp_path, monkeypatch
    ):
        store, _, reference, _, _, result = _published(tmp_path)
        before = (store.catalog_path.read_bytes(), store.path.read_bytes())
        with monkeypatch.context() as patch:

            def denied(*args, **kwargs):
                raise sqlite3.OperationalError("catalog open denied")

            patch.setattr(catalog.sqlite3, "connect", denied)
            with pytest.raises(catalog.CatalogError, match="catalog open denied"):
                store.catalog.sources()

        assert (store.catalog_path.read_bytes(), store.path.read_bytes()) == before
        assert store.catalog.result(reference) == result

    def test_unsupported_filesystem_lock_fails_before_writing_and_can_be_retried(
        self, tmp_path, monkeypatch
    ):
        store, source, _, _, _, _ = _published(tmp_path)
        current = inventory.Inventory(store.root)
        current.sources[str(source)]["complete"] = False
        before = (store.catalog_path.read_bytes(), store.path.read_bytes())
        with monkeypatch.context() as patch:

            def unsupported(*args):
                raise OSError(errno.ENOLCK, "filesystem locks unavailable")

            patch.setattr(catalog.fcntl, "flock", unsupported)
            with pytest.raises(catalog.CatalogError, match="Catalog writer failed"):
                current.save()

        assert (store.catalog_path.read_bytes(), store.path.read_bytes()) == before

        current.save()

        assert inventory.Inventory(store.root).sources[str(source)]["complete"] is False

    @pytest.mark.parametrize("query", ["records", "result", "token"])
    def test_public_reference_queries_reject_escape_without_reading_external_evidence(
        self, tmp_path, query
    ):
        store, _, _, _, _, _ = _published(tmp_path)
        external = tmp_path / "outside.json"
        external.write_bytes(b"foreign evidence")
        before = store.catalog_path.read_bytes()
        with pytest.raises(catalog.CatalogError, match="escapes"):
            if query == "records":
                store.catalog.records(references=["../outside.json"])
            else:
                getattr(store.catalog, query)("../outside.json")

        assert external.read_bytes() == b"foreign evidence"
        assert store.catalog_path.read_bytes() == before

    @pytest.mark.parametrize(
        "field,value", [("generation", 999), ("metadata_hash", "d" * 128)]
    )
    def test_retired_result_binding_is_an_error_even_with_valid_export(
        self, tmp_path, field, value
    ):
        store, _, reference, metadata, _, _ = _published(tmp_path)
        exported = metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_bytes()
        with sqlite3.connect(store.catalog_path) as connection:
            connection.execute(
                "UPDATE results SET " + field + "=? WHERE reference=?",
                (value, os.fsencode(reference)),
            )

        before = store.catalog_path.read_bytes()
        with pytest.raises(catalog.CatalogError, match="retired"):
            store.catalog.result(reference)

        with pytest.raises(catalog.CatalogError, match="retired"):
            inventory.CheckSession(str(metadata)).load()

        assert store.catalog_path.read_bytes() == before
        assert (
            metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_bytes() == exported
        )


# ---------------------------------------------------------------------------
# Source ownership and exports during initialization
# ---------------------------------------------------------------------------

class TestInitializationOwnershipAndExports:
    def test_publication_updates_aliases_without_resolving_unrelated_records(
        self, tmp_path, monkeypatch
    ):
        root, source = tmp_path / BUILD_NAME, tmp_path / LESSON_NAME
        source.write_text("Legacy source.\n")
        reference, metadata, block = _write_record(root, source)
        other, _, _ = _write_record(root, source, ordinal=2)
        state = inventory.Inventory(root)
        store = state.catalog
        record = state.record(reference, str(source))
        alias_dir = metadata.parent.with_name("alias")
        alias_dir.symlink_to(metadata.parent, target_is_directory=True)
        alias = (alias_dir / metadata.name).relative_to(root).as_posix()
        records = {reference: record, alias: record, other: state.record(other, str(source))}
        store.initialize({str(source): {
            "source_hash": None,
            "complete": False,
            "records": records,
            "projects": inventory.project_fingerprints(records),
        }})
        token = store.token(reference)
        assert token is not None
        result = _evidence(block)
        resolve = store._reference
        resolved = []

        def track_resolution(name):
            resolved.append(name)
            return resolve(name)

        monkeypatch.setattr(store, "_reference", track_resolution)
        store.publish(reference, result, token, result["fingerprint"])

        saved = store.sources()[0][str(source)]["records"]
        assert saved[reference]["check"] == saved[alias]["check"]
        assert saved[reference]["check"]["timestamp"] == result["timestamp"]
        assert saved[other].get("check") is None
        assert other not in resolved

    @pytest.mark.parametrize("conflict", ["aliases", "sources"])
    def test_first_import_rejects_conflicting_canonical_ownership_transactionally(
        self, tmp_path, conflict
    ):
        root, source = tmp_path / BUILD_NAME, tmp_path / LESSON_NAME
        source.write_text("Legacy source.\n")
        reference, metadata, _ = _write_record(root, source)
        store = inventory.Inventory(root)
        record = store.record(reference, str(source))
        records = {reference: record}
        entry = {
            "source_hash": None,
            "complete": False,
            "records": records,
            "projects": inventory.project_fingerprints(records),
        }
        sources = {str(source): entry}
        if conflict == "aliases":
            alias = metadata.parent.with_name("alias")
            alias.symlink_to(metadata.parent, target_is_directory=True)
            alias_reference = (alias / metadata.name).relative_to(root).as_posix()
            different = copy.deepcopy(record)
            different["check"] = {
                "timestamp": 1.0,
                "fingerprint": None,
                "status_ok": False,
                "last_successful": None,
            }
            records[alias_reference] = different
            entry["projects"] = inventory.project_fingerprints(records)
        else:
            other = tmp_path / OTHER_SOURCE_NAME
            other.write_text("Other legacy source.\n")
            different = copy.deepcopy(record)
            different["block"]["rst_file"] = str(other)
            other_records = {reference: different}
            sources[str(other)] = {
                "source_hash": None,
                "complete": False,
                "records": other_records,
                "projects": inventory.project_fingerprints(other_records),
            }

        before = metadata.read_bytes()
        with pytest.raises(
            catalog.CatalogError, match="(?i)conflicting|another source"
        ):
            store.catalog.initialize(sources)

        assert not store.catalog_path.exists()
        assert metadata.read_bytes() == before
        assert list(store.catalog_path.parent.glob(".catalog-*.sqlite3*")) == []

    def test_orphan_initial_results_do_not_create_current_ownership(self, tmp_path):
        root, source = tmp_path / BUILD_NAME, tmp_path / LESSON_NAME
        source.write_text("Legacy source.\n")
        reference, _, block = _write_record(root, source)
        store = inventory.Inventory(root)
        record = store.record(reference, str(source))
        entry = {
            "source_hash": None,
            "complete": False,
            "records": {reference: record},
            "projects": inventory.project_fingerprints({reference: record}),
        }
        orphan = "projects/Foreign/unknown/block_info.json"
        store.catalog.initialize(
            {str(source): entry},
            {reference: _evidence(block), orphan: _evidence(block)},
        )

        assert set(store.catalog.records()) == {reference}
        assert [row["reference"] for row in store.catalog.query_results()] == [
            reference
        ]
        assert store.catalog.result(orphan) is None
        assert not (root / "projects/Foreign").exists()

    def test_initial_export_failure_keeps_committed_canonical_data_and_old_export(
        self, tmp_path, monkeypatch
    ):
        root, source = tmp_path / BUILD_NAME, tmp_path / LESSON_NAME
        source.write_text("Legacy source.\n")
        reference, metadata, block = _write_record(root, source)
        store = inventory.Inventory(root)
        record = store.record(reference, str(source))
        entry = {
            "source_hash": None,
            "complete": False,
            "records": {reference: record},
            "projects": inventory.project_fingerprints({reference: record}),
        }
        store.path.parent.mkdir()
        store.path.write_text('{"schema":1,"sources":{}}')
        before = (store.path.read_bytes(), store.path.stat().st_mtime_ns)
        result = _evidence(block)
        reached = []
        with monkeypatch.context() as patch:

            def denied(path, value):
                reached.append(path)
                raise OSError("initial inventory export denied")

            patch.setattr(catalog, "_atomic_json", denied)
            with pytest.raises(catalog.ExportError, match="initialized"):
                store.catalog.initialize({str(source): entry}, {reference: result})

        assert reached == [store.path]
        assert (store.path.read_bytes(), store.path.stat().st_mtime_ns) == before
        assert catalog.Catalog(root).sources()[0] == {str(source): entry}
        assert store.catalog.result(reference) == result

        store.catalog.regenerate_exports()

        assert json.loads(store.path.read_text())["sources"] == {str(source): entry}
        assert (
            json.loads(metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_text())
            == result
        )


# ---------------------------------------------------------------------------
# Reporting failures while discovering extracted records
# ---------------------------------------------------------------------------

class TestCatalogDiscoveryFailures:
    @pytest.mark.parametrize("selection", ["records", "projects", "global"])
    @pytest.mark.parametrize("collect_skipped", [False, True])
    def test_catalog_read_failure_is_named_and_never_falls_back_to_physical_records(
        self, tmp_path, monkeypatch, capsys, selection, collect_skipped
    ):
        store, source, reference, metadata, _, _ = _published(tmp_path)
        selected = None
        if selection != "global":
            selected = store.root / "selected.json"
            ep.ProjectsList(
                {PROJECT_NAME: True},
                records={str(source): [reference]} if selection == "records" else None,
            ).to_json_file(str(selected))

        before = (
            store.catalog_path.read_bytes(),
            store.path.read_bytes(),
            metadata.read_bytes(),
        )

        def denied(*args, **kwargs):
            raise catalog.CatalogError("selected catalog read denied")

        monkeypatch.setattr(catalog.Catalog, "records", denied)
        monkeypatch.setattr(
            Path,
            "rglob",
            lambda *args: pytest.fail("catalog failure scanned legacy output"),
        )
        skipped = [] if collect_skipped else None

        assert (
            check_projects.get_projects(
                str(store.root), str(selected) if selected else None, skipped=skipped
            )
            == {}
        )

        output = capsys.readouterr().out

        assert "ERROR" in output
        assert "selected catalog read denied" in output

        if collect_skipped:
            assert skipped == [str(store.catalog_path)]

        assert (
            store.catalog_path.read_bytes(),
            store.path.read_bytes(),
            metadata.read_bytes(),
        ) == before

    @pytest.mark.parametrize("collect_skipped", [False, True])
    def test_selected_retired_record_is_excluded_even_while_its_metadata_remains(
        self, tmp_path, collect_skipped, capsys
    ):
        store, source, reference, metadata, _, _ = _published(tmp_path)
        selection = store.root / "selected.json"
        ep.ProjectsList(
            {PROJECT_NAME: True}, records={str(source): [reference]}
        ).to_json_file(str(selection))
        inventory.Inventory(store.root).invalidate_source(str(source))
        before = metadata.read_bytes()
        skipped = [] if collect_skipped else None

        assert (
            check_projects.get_projects(
                str(store.root), str(selection), skipped=skipped
            )
            == {}
        )
        assert "not current in catalog" in capsys.readouterr().out
        assert metadata.read_bytes() == before

        if collect_skipped:
            assert skipped == [str(metadata)]

        assert reference not in store.catalog.records()

    def test_empty_legacy_project_list_is_readonly(self, tmp_path):
        root = tmp_path / BUILD_NAME
        root.mkdir()
        selected = root / "selected.json"
        ep.ProjectsList({}).to_json_file(str(selected))
        before = (selected.read_bytes(), selected.stat().st_mtime_ns)

        assert check_projects.get_projects(str(root), str(selected)) == {}
        assert not (root / STATE_DIRECTORY).exists()
        assert (selected.read_bytes(), selected.stat().st_mtime_ns) == before

    def test_legacy_discovery_error_is_reported_when_no_skipped_list_is_requested(
        self, tmp_path, capsys
    ):
        store, _, reference, metadata, _, _ = _published(tmp_path)
        with sqlite3.connect(store.catalog_path) as connection:
            connection.execute(
                "INSERT INTO discovery_errors VALUES (?,?)",
                (
                    os.fsencode("projects/Legacy/lost/block_info.json"),
                    b"invalid legacy input",
                ),
            )

        projects = check_projects.get_projects(str(store.root))

        assert projects[PROJECT_NAME][0][1] == str(metadata)
        assert "invalid legacy input" in capsys.readouterr().out
        assert reference in store.catalog.records()

    @pytest.mark.parametrize("damage", ["missing_project", "metadata_digest"])
    def test_literal_block_rejection_preserves_named_error_with_optional_skipped_collection(
        self, tmp_path, capsys, damage
    ):
        reference, metadata, block = _write_record(
            tmp_path / BUILD_NAME, tmp_path / LESSON_NAME
        )
        if damage == "missing_project":
            block.project = None
            block.to_json_file(str(metadata))
            skipped = []

            assert (
                check_projects.get_blocks(
                    [str(metadata)], skipped=skipped, literal=True
                )
                == {}
            )
            assert skipped == [str(metadata)]
            assert "Block has no project" in capsys.readouterr().out
        else:
            expected = {str(metadata): {"metadata_hash": "d" * 128}}

            assert inventory.digest(metadata.read_bytes()) != "d" * 128
            assert (
                check_projects.get_blocks(
                    [str(metadata)], literal=True, expected_records=expected
                )
                == {}
            )
            assert "metadata does not match selection" in capsys.readouterr().out

        assert reference.endswith("block_info.json")
        assert metadata.is_file()


# ---------------------------------------------------------------------------
# Source ownership and timestamps without a catalog
# ---------------------------------------------------------------------------

class TestStandaloneSessionOwnershipAndTimes:
    @pytest.mark.parametrize("missing", ["overall", "phase"])
    def test_legacy_unknown_time_remains_unknown_without_creating_a_catalog(
        self, tmp_path, missing
    ):
        root, source = tmp_path / BUILD_NAME, tmp_path / LESSON_NAME
        source.write_text("Legacy input.\n")
        reference, metadata, block = _write_record(root, source)
        store = inventory.Inventory(root)
        record = store.record(reference, str(source))
        entry = {
            "source_hash": None,
            "complete": False,
            "records": {reference: record},
            "projects": inventory.project_fingerprints({reference: record}),
        }
        store.path.parent.mkdir()
        store.path.write_text(
            json.dumps({"schema": 1, "sources": {str(source): entry}})
        )
        result = _evidence(block)
        if missing == "overall":
            del result["timestamp"]
        else:
            del result["checks"]["BUILD"]["timestamp"]

        exported = metadata.with_name(constants.BLOCK_CHECKS_FILENAME)
        exported.write_text(json.dumps(result))
        before = (
            exported.read_bytes(),
            exported.stat().st_mtime_ns,
            store.path.read_bytes(),
        )
        session = inventory.CheckSession(str(metadata))

        assert session.catalog is None
        assert session.load() is None
        assert (
            exported.read_bytes(),
            exported.stat().st_mtime_ns,
            store.path.read_bytes(),
        ) == before
        assert not store.catalog_path.exists()
        assert not store.catalog_path.with_name(LOCK_FILENAME).exists()

    def test_catalog_created_after_standalone_session_cannot_receive_its_old_publication(
        self, tmp_path
    ):
        root, source = tmp_path / BUILD_NAME, tmp_path / LESSON_NAME
        source.write_text("Legacy input.\n")
        reference, metadata, block = _write_record(root, source)
        raw = _evidence(block)
        exported = metadata.with_name(constants.BLOCK_CHECKS_FILENAME)
        exported.write_text(json.dumps(raw))
        session = inventory.CheckSession(str(metadata))

        assert session.catalog is None

        loaded = session.load()

        assert loaded is not None

        store = inventory.Inventory(root)
        store.adopt_legacy()
        before = (
            store.catalog_path.read_bytes(),
            store.catalog.sources(),
            exported.read_bytes(),
        )
        with pytest.raises(catalog.ConflictError, match="initialized during checking"):
            session.save(loaded, raw["fingerprint"])

        assert (
            store.catalog_path.read_bytes(),
            store.catalog.sources(),
            exported.read_bytes(),
        ) == before
        assert store.catalog.result(reference) == raw

    def test_unowned_metadata_cannot_open_a_session_in_an_existing_catalog(
        self, tmp_path
    ):
        store, _, _, _, _, _ = _published(tmp_path)
        _, orphan, _ = _write_record(
            store.root, tmp_path / OTHER_SOURCE_NAME, project="Orphan"
        )
        before = (
            store.catalog.sources(),
            store.catalog_path.read_bytes(),
            orphan.read_bytes(),
        )
        with pytest.raises(catalog.ConflictError, match="not current"):
            inventory.CheckSession(str(orphan))

        assert (
            store.catalog.sources(),
            store.catalog_path.read_bytes(),
            orphan.read_bytes(),
        ) == before


# ---------------------------------------------------------------------------
# Deleting and recreating catalog sources
# ---------------------------------------------------------------------------

class TestCatalogSourceLifetimes:
    @pytest.fixture
    def recreated_owner(self, tmp_path, cycles, reused):
        case = begin_owner_history(tmp_path, reused)
        for cycle in range(cycles):
            recreate_owner(case, cycle)
        return case

    @pytest.mark.parametrize("cycles", [1, 3])
    @pytest.mark.parametrize("reused", [False, True])
    def test_session_cannot_overwrite_a_recreated_owner_with_identical_metadata(
        self, recreated_owner, cycles, reused
    ):
        case = recreated_owner
        for stage in case.stages:
            assert stage.reference == case.target.reference
            assert stage.metadata == case.target.metadata
            assert stage.committed is not None
            assert stage.committed["status_ok"] is reused
            if reused:
                assert stage.committed == case.target.result
            assert isinstance(stage.error, catalog.ConflictError)
            assert "replaced or removed" in str(stage.error)
            assert stage.after == stage.before
            assert stage.result_after == stage.committed

    @pytest.mark.parametrize("cycles", [1, 3])
    @pytest.mark.parametrize("reused", [False, True])
    def test_recreated_owner_has_a_new_generation_without_changing_unrelated_sources(
        self, recreated_owner, cycles, reused
    ):
        case = recreated_owner
        for stage in case.stages:
            removed = stage.removed
            assert str(case.target.source) not in removed.names
            assert removed.sources == ({}, {})
            assert removed.records == {}
            assert removed.token is None
            assert removed.result is None
            assert case.target.reference not in removed.result_references
            assert str(case.target.source) not in removed.exported_sources
            assert not removed.directory_exists
            assert {
                key: stage.token[key]
                for key in ("source", "metadata_hash", "fingerprint")
            } == {
                key: case.old_token[key]
                for key in ("source", "metadata_hash", "fingerprint")
            }
            assert stage.token["generation"] > stage.prior_generation
            assert stage.independent == case.independent
            assert stage.independent_result == case.independent_result
            assert stage.independent_token == case.independent_token

    @pytest.mark.parametrize("cycles", [1, 3])
    @pytest.mark.parametrize("reused", [False, True])
    def test_fresh_session_after_owner_recreation_reuses_exact_saved_evidence(
        self, recreated_owner, cycles, reused
    ):
        case = recreated_owner
        fresh = inventory.CheckSession(str(case.target.metadata))
        loaded = fresh.load()

        assert loaded is not None
        assert loaded.status_ok is reused
        before = warm_evidence_state(case.store, case.target.metadata)

        fresh.save(loaded, loaded.fingerprint, reused=True)

        assert warm_evidence_state(case.store, case.target.metadata) == before

    @pytest.mark.parametrize("cycles", [1, 3])
    def test_stale_inventory_cannot_replace_recreated_source_revision(
        self, tmp_path, cycles
    ):
        store, values = _several_sources(tmp_path)
        source, reference, _, _, _ = values[0]
        unrelated = values[1]
        independent = copy.deepcopy(store.catalog.sources([str(unrelated.source)]))
        stale = inventory.Inventory(store.root)
        stale.sources[str(source)]["complete"] = False
        expected = copy.deepcopy(stale.sources[str(source)])
        for cycle in range(cycles):
            inventory.Inventory(store.root).remove_source(str(source))
            recreated_reference, _, _ = _write_record(store.root, source)

            assert recreated_reference == reference

            source.write_text("New source revision {}.\n".format(cycle))
            current = inventory.Inventory(store.root)
            current.replace_source(
                str(source), inventory.digest(source.read_bytes()), [reference], True
            )
            expected = copy.deepcopy(current.sources[str(source)])
            before = (
                current.catalog.sources(),
                current.catalog_path.read_bytes(),
                current.path.read_bytes(),
            )
            with pytest.raises(catalog.ConflictError, match="reload"):
                stale.save()

            assert (
                current.catalog.sources(),
                current.catalog_path.read_bytes(),
                current.path.read_bytes(),
            ) == before
            assert inventory.Inventory(current.root).sources[str(source)] == expected
            assert expected["source_hash"] == inventory.digest(source.read_bytes())
            assert current.catalog.sources([str(unrelated.source)]) == independent

        reloaded = inventory.Inventory(store.root)
        reloaded.sources[str(source)]["complete"] = False
        reloaded.save()
        actual = inventory.Inventory(store.root).sources[str(source)]

        assert actual == dict(expected, complete=False)
        assert reloaded.catalog.sources([str(unrelated.source)]) == independent


# ---------------------------------------------------------------------------
# Preserving filesystem project names
# ---------------------------------------------------------------------------

class TestFilesystemProjectIdentity:
    @pytest.mark.parametrize("mode", ["new", "legacy_inventory", "legacy_metadata"])
    @pytest.mark.parametrize(
        "project_bytes", ["Literal 'é Project [%_".encode(), b"Project-\xff"]
    )
    def test_accepted_filesystem_project_roundtrips_new_and_migrated_catalogs(
        self, tmp_path, mode, project_bytes
    ):
        project = os.fsdecode(project_bytes)
        source = tmp_path / LESSON_NAME
        source.write_text("Ordinary UTF-8 source without a project declaration.\n")
        root = tmp_path / BUILD_NAME
        reference, metadata, block = _write_record(root, source, project=project)
        original_metadata = metadata.read_bytes()

        assert os.fsencode(metadata.parent.parent.name) == project_bytes

        store = inventory.Inventory(root)
        record = store.record(reference, str(source))
        entry = {
            "source_hash": inventory.digest(source.read_bytes()),
            "complete": True,
            "records": {reference: record},
            "projects": inventory.project_fingerprints({reference: record}),
        }
        inventory.validate_sources({str(source): entry})
        raw = _evidence(block)
        if mode.startswith("legacy"):
            metadata.with_name(constants.BLOCK_CHECKS_FILENAME).write_text(
                json.dumps(raw)
            )
            if mode == "legacy_inventory":
                store.path.parent.mkdir(exist_ok=True)
                store.path.write_text(
                    json.dumps({"schema": 1, "sources": {str(source): entry}})
                )

            store = inventory.Inventory(root)

            assert not store.catalog.exists

            store.adopt_legacy()
        else:
            store.sources[str(source)] = entry
            store.save()
            token = store.catalog.token(reference)

            assert token is not None

            store.catalog.publish(reference, raw, token, raw["fingerprint"])

        assert store.catalog.exists
        assert metadata.read_bytes() == original_metadata

        current = inventory.Inventory(root).sources[str(source)]

        assert current["complete"] is (mode != "legacy_metadata")
        assert current["source_hash"] == (
            None if mode == "legacy_metadata" else entry["source_hash"]
        )
        assert current["records"][reference]["block"]["project"] == project
        assert set(store.catalog.records(projects=[project])) == {reference}
        assert store.catalog.records(projects=[project + "suffix"]) == {}
        assert store.catalog.records(projects=["' OR 1=1 --"]) == {}
        assert store.catalog.result(reference) == raw

        store.catalog.regenerate_exports()

        assert metadata.read_bytes() == original_metadata
        assert (
            json.loads(metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_text())
            == raw
        )
        assert (
            json.loads(store.path.read_text())["sources"] == store.catalog.sources()[0]
        )

        reopened = reopen_catalog("project", root, project, reference)

        assert reopened.returncode == 0, reopened.stdout + reopened.stderr

        sources, records, outcome = json.loads(reopened.stdout)

        assert sources == store.catalog.sources()[0]
        assert records == store.catalog.records(projects=[project])
        assert outcome == raw
        assert os.fsencode(metadata.parent.parent.name) == project_bytes


# ---------------------------------------------------------------------------
# Validating source ownership before deleting output
# ---------------------------------------------------------------------------

class TestGuardedPhysicalCleanup:
    @pytest.mark.parametrize("operation", ["remove", "replace"])
    @pytest.mark.parametrize("revision", ["recreated", "updated"])
    def test_stale_cleanup_rejects_before_deleting_newer_owner_files(
        self, tmp_path, operation, revision
    ):
        store, values = _several_sources(tmp_path)
        source, reference, metadata, block, _ = values[0]
        stale = inventory.Inventory(store.root)
        if revision == "recreated":
            inventory.Inventory(store.root).remove_source(str(source))
            new_reference, _, block = _write_record(store.root, source)

            assert new_reference == reference
        else:
            source.write_text("Genuinely newer source bytes.\n")
            (metadata.parent / SOURCE_NAME).write_text(
                "/* Newer physical output must survive. */\n"
            )

        current = inventory.Inventory(store.root)
        current.replace_source(
            str(source), inventory.digest(source.read_bytes()), [reference], True
        )
        token = current.catalog.token(reference)

        assert token is not None

        raw = _evidence(block, status=False, timestamp=900.0)
        current.catalog.publish(reference, raw, token, raw["fingerprint"])
        before_files = _owned_file_state(current)

        assert (
            len([name for name in before_files if Path(name).parent == metadata.parent])
            == 5
        )

        before = copy.deepcopy(
            (current.catalog.sources(), current.catalog.query_results())
        )
        exported = (current.path.read_bytes(), current.path.stat().st_mtime_ns)
        with pytest.raises(catalog.ConflictError, match="reload"):
            _cleanup_source(stale, source, operation)

        assert _owned_file_state(current) == before_files
        assert (current.catalog.sources(), current.catalog.query_results()) == before
        assert (current.path.read_bytes(), current.path.stat().st_mtime_ns) == exported
        assert current.catalog.token(reference) == token
        assert current.catalog.result(reference) == raw

    @pytest.mark.parametrize("operation", ["remove", "replace"])
    def test_current_owner_cleanup_removes_only_its_obsolete_outputs(
        self, tmp_path, operation
    ):
        store, values = _several_sources(tmp_path)
        source, reference, metadata, _, _ = values[0]
        unrelated = {
            name: state
            for name, state in _owned_file_state(store).items()
            if Path(name).parent != metadata.parent
        }
        independent = store.catalog.sources([str(values[1].source)])
        _cleanup_source(inventory.Inventory(store.root), source, operation)

        assert not metadata.parent.exists()
        assert store.catalog.result(reference) is None
        assert store.catalog.records(references=[reference]) == {}

        if operation == "remove":
            assert store.catalog.sources([str(source)]) == ({}, {})
        else:
            entry = inventory.Inventory(store.root).sources[str(source)]

            assert entry["complete"] is True
            assert entry["records"] == {}
            assert entry["projects"] == {}
            assert "retained_records" not in entry

        assert {
            name: (Path(name).read_bytes(), Path(name).stat().st_mtime_ns)
            for name in unrelated
        } == unrelated
        assert store.catalog.sources([str(values[1].source)]) == independent

    def test_all_source_guards_finish_before_first_destructive_callback(self, tmp_path):
        store, values = _several_sources(tmp_path)
        first, second = values[:2]
        baseline, generations = store.catalog.sources()
        newer = copy.deepcopy(baseline[str(second[0])])
        newer["complete"] = False
        store.catalog.apply({str(second[0]): newer}, baseline, generations, {}, {}, {})
        requested = copy.deepcopy(baseline[str(second[0])])
        requested["source_hash"] = "d" * 128
        changes = {str(first.source): None, str(second[0]): requested}
        before_files = _owned_file_state(store)
        before = (
            store.catalog.sources(),
            store.catalog.query_results(),
            store.path.read_bytes(),
        )
        reached = []

        def delete_first():
            reached.append(first.reference)
            shutil.rmtree(first.metadata.parent)

        with pytest.raises(catalog.ConflictError, match="reload"):
            store.catalog.apply(
                changes, baseline, generations, {}, {}, {}, before_commit=delete_first
            )

        assert reached == []
        assert _owned_file_state(store) == before_files
        assert (
            store.catalog.sources(),
            store.catalog.query_results(),
            store.path.read_bytes(),
        ) == before

    def test_full_unchanged_empty_replacement_still_validates_its_source_guard(
        self, tmp_path
    ):
        store, source, _, _, _ = _stored(tmp_path)
        store.replace_source(
            str(source), inventory.digest(source.read_bytes()), [], True
        )
        stale = inventory.Inventory(store.root)
        current = inventory.Inventory(store.root)
        current.sources[str(source)]["complete"] = False
        current.save()
        before = (
            current.catalog.sources(),
            current.catalog_path.read_bytes(),
            current.path.read_bytes(),
        )
        with pytest.raises(catalog.ConflictError, match="reload"):
            stale.replace_source(
                str(source), inventory.digest(source.read_bytes()), [], True
            )

        assert (
            current.catalog.sources(),
            current.catalog_path.read_bytes(),
            current.path.read_bytes(),
        ) == before

        fresh = inventory.Inventory(store.root)
        fresh.replace_source(
            str(source), inventory.digest(source.read_bytes()), [], True
        )

        assert inventory.Inventory(store.root).sources[str(source)]["complete"] is True

        fresh.replace_source(
            str(source), inventory.digest(source.read_bytes()), [], True
        )

        assert inventory.Inventory(store.root).sources[str(source)]["records"] == {}

    @pytest.mark.parametrize("operation", ["remove", "replace"])
    def test_actual_current_cleanup_failure_preserves_the_promised_recovery_state(
        self, tmp_path, operation
    ):
        store, source, reference, metadata, _, raw = _published(tmp_path)
        store = inventory.Inventory(store.root)

        assert os.geteuid() != 0, "permission failure requires an unprivileged process"

        before_files = _owned_file_state(store)
        previous = store.sources[str(source)]
        mode = stat.S_IMODE(metadata.parent.stat().st_mode)
        metadata.parent.chmod(0o500)
        try:
            with pytest.raises((OSError, catalog.CatalogError)):
                _cleanup_source(store, source, operation)
        finally:
            metadata.parent.chmod(mode)

        assert _owned_file_state(store) == before_files

        current = inventory.Inventory(store.root)
        if operation == "remove":
            entry = current.sources[str(source)]

            assert entry["source_hash"] is None
            assert entry["complete"] is False
            assert entry["records"] == {}
            assert set(entry["retained_records"]) == {reference}
            assert current.catalog.result(reference) is None
        else:
            assert current.sources[str(source)] == previous
            assert store.sources[str(source)] == previous
            assert current.catalog.result(reference) == raw

        _cleanup_source(current, source, operation)

        assert not metadata.parent.exists()
        assert current.catalog.result(reference) is None

    @pytest.mark.parametrize("operation", ["remove", "replace"])
    def test_postcommit_export_failure_does_not_resurrect_cleaned_source(
        self, tmp_path, monkeypatch, operation
    ):
        store, source, reference, metadata, _, _ = _published(tmp_path)
        old_export = store.path.read_bytes()
        reached = []
        original = catalog._atomic_json

        def denied(path, value):
            if path == store.path:
                reached.append(path)
                raise OSError("compatible inventory publication denied")

            return original(path, value)

        with monkeypatch.context() as patch:
            patch.setattr(catalog, "_atomic_json", denied)
            with pytest.raises(catalog.ExportError, match="committed"):
                _cleanup_source(store, source, operation)

        assert reached == [store.path]
        assert store.path.read_bytes() == old_export
        assert not metadata.parent.exists()
        assert store.catalog.result(reference) is None

        current = inventory.Inventory(store.root)
        if operation == "remove":
            assert str(source) not in current.sources
        else:
            entry = current.sources[str(source)]

            assert entry["complete"] is True
            assert entry["records"] == {}
            assert "retained_records" not in entry

        current.catalog.regenerate_exports()

        assert json.loads(store.path.read_text())["sources"] == current.sources


_RAW_PROJECTION_STRINGS = [
    "Literal 'é [%_",
    os.fsdecode(b"raw-\xff"),
    "\ud800",
    "NUL\0literal",
]


# ---------------------------------------------------------------------------
# Preserving serialized JSON data
# ---------------------------------------------------------------------------

class TestRawProjectionCompatibility:
    @pytest.mark.parametrize("mode", ["initialize", "legacy"])
    @pytest.mark.parametrize(
        "field",
        ["phase_name", "version", "cmdline", "logfile", "fingerprint", "text_hash"],
    )
    @pytest.mark.parametrize("value", _RAW_PROJECTION_STRINGS)
    def test_accepted_raw_strings_survive_public_json_catalog_queries_and_reopen(
        self, tmp_path, mode, field, value
    ):
        store, reference, metadata, expected, phase = _initialize_raw_evidence(
            tmp_path, mode, field, value
        )

        assert store.catalog.result(reference) == expected

        version = expected["checks"][phase]["version"]
        row = [{"reference": reference, "result": expected}]

        assert store.catalog.query_results(phase=phase, version=version) == row
        assert store.catalog.query_results(version=version) == row
        assert (
            store.catalog.query_results(phase=phase + "different", version=version)
            == []
        )
        assert (
            store.catalog.query_results(phase=phase, version=version + "different")
            == []
        )
        assert store.catalog.unverified(phase, version) == []
        assert store.catalog.unverified(phase, version + "different") == [reference]

        store.catalog.regenerate_exports()

        assert (
            json.loads(metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_text())
            == expected
        )

        reopened = reopen_catalog(
            "projection",
            store.root,
            reference,
            json.dumps({"phase": phase, "version": version}),
        )

        assert reopened.returncode == 0, reopened.stdout + reopened.stderr
        assert json.loads(reopened.stdout) == [expected, row, []]

    @pytest.mark.parametrize("mode", ["initialize", "legacy"])
    @pytest.mark.parametrize("field", ["version", "cmdline", "logfile"])
    @pytest.mark.parametrize("omitted", [False, True])
    def test_optional_none_and_missing_projection_fields_remain_distinct(
        self, tmp_path, mode, field, omitted
    ):
        store, reference, metadata, expected, phase = _initialize_raw_evidence(
            tmp_path, mode, field, None, omitted=omitted
        )

        assert (field not in expected["checks"][phase]) is omitted
        assert store.catalog.result(reference) == expected
        assert store.catalog.query_results(phase=phase) == [
            {"reference": reference, "result": expected}
        ]

        store.catalog.regenerate_exports()
        saved = json.loads(
            metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_text()
        )

        assert saved == expected
        assert (field not in saved["checks"][phase]) is omitted

    @pytest.mark.parametrize("message", _RAW_PROJECTION_STRINGS)
    def test_discovery_messages_preserve_accepted_json_strings_and_literal_queries(
        self, tmp_path, message
    ):
        store, _, _, _, _ = _stored(tmp_path)
        sources = store.catalog.sources()[0]
        legacy_store(store)
        target = "projects/Broken/old/block_info.json"
        store.catalog.initialize(sources, errors={target: message})
        expected = json.loads(json.dumps(message))

        assert store.catalog.errors() == {target: expected}
        assert store.catalog.errors(references=[target]) == {target: expected}
        assert store.catalog.errors(projects=["Broken"]) == {target: expected}
        assert store.catalog.errors(projects=["Broken%_"]) == {}

        reopened = reopen_catalog("errors", store.root)

        assert reopened.returncode == 0, reopened.stdout + reopened.stderr
        assert json.loads(reopened.stdout) == {target: expected}

        store.catalog.regenerate_exports()

        assert store.catalog.errors() == {target: expected}

    def test_natural_legacy_error_under_a_byte_named_project_remains_discoverable(
        self, tmp_path
    ):
        source = tmp_path / LESSON_NAME
        source.write_text("Ordinary UTF8 input.\n")
        root = tmp_path / BUILD_NAME
        reference, metadata, _ = _write_record(
            root, source, project=os.fsdecode(b"Broken-\xff")
        )
        value = json.loads(metadata.read_text())
        value["line_end"] = value["line_start"]
        metadata.write_text(json.dumps(value))
        before = metadata.read_bytes()
        store = inventory.Inventory(root)
        store.adopt_legacy()
        expected = "Invalid inventoried block identity: " + reference

        assert store.catalog.errors() == {reference: expected}
        assert store.catalog.errors(references=[reference]) == {reference: expected}
        assert store.catalog.records() == {}
        assert store.catalog.source_names() == []
        assert metadata.read_bytes() == before


class TestSerializedProjectionIdentity:
    @pytest.mark.parametrize("mode", ["direct_initialize", "legacy_json"])
    @pytest.mark.parametrize("paired_field", ["phase", "version", "both"])
    def test_projection_queries_match_the_public_serialized_payload(
        self, tmp_path, mode, paired_field
    ):
        source = tmp_path / LESSON_NAME
        source.write_text("Ordinary UTF8 source.\n")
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
        pair = "\ud800\udc00"
        phase_input = pair if paired_field in {"phase", "both"} else "RUN"
        version_input = pair if paired_field in {"version", "both"} else "fixture RUN"
        if phase_input != "RUN":
            raw["checks"][phase_input] = raw["checks"].pop("RUN")

        raw["checks"][phase_input]["version"] = version_input
        raw["completed_checks"] = sorted(raw["checks"])

        assert catalog.validate_result(raw) == raw

        checks.BlockCheck(**raw).to_json_file(
            str(metadata.with_name(constants.BLOCK_CHECKS_FILENAME))
        )
        expected = json.loads(json.dumps(raw))

        assert (
            json.loads(metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_text())
            == expected
        )

        phase = json.loads(json.dumps(phase_input))
        version = json.loads(json.dumps(version_input))

        assert phase != phase_input or version != version_input

        if mode == "direct_initialize":
            store.catalog.initialize(sources, {reference: raw})
        else:
            store.path.parent.mkdir(exist_ok=True)
            store.path.write_text(json.dumps({"schema": 1, "sources": sources}))
            store = inventory.Inventory(root)
            store.adopt_legacy()

        assert store.catalog.result(reference) == expected

        row = [{"reference": reference, "result": expected}]

        assert store.catalog.query_results(phase=phase, version=version) == row
        assert store.catalog.query_results(version=version) == row
        assert store.catalog.unverified(phase, version) == []
        assert (
            store.catalog.query_results(phase=phase_input, version=version_input) == []
        )
        assert store.catalog.unverified(phase_input, version_input) == [reference]

        store.catalog.regenerate_exports()

        assert (
            json.loads(metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_text())
            == expected
        )

        reopened = catalog.Catalog(root)

        assert reopened.result(reference) == expected
        assert reopened.query_results(phase=phase, version=version) == row


class TestMalformedProjectionStorage:
    @pytest.mark.parametrize("message", ["wrong TEXT representation", 17])
    def test_discovery_message_wrong_storage_type_is_a_named_readonly_error(
        self, tmp_path, message
    ):
        store, _, _, _, _, _ = _published(tmp_path)
        reference = "projects/Invalid/lost/block_info.json"
        with sqlite3.connect(store.catalog_path) as connection:
            connection.execute(
                "INSERT INTO discovery_errors VALUES (?,?)",
                (os.fsencode(reference), message),
            )

        before = (
            store.catalog_path.read_bytes(),
            store.catalog_path.stat().st_mtime_ns,
            store.path.read_bytes(),
            store.path.stat().st_mtime_ns,
        )
        with pytest.raises(
            catalog.CatalogError, match="Invalid catalog discovery message projection"
        ):
            catalog.Catalog(store.root).errors(references=[reference])

        assert (
            store.catalog_path.read_bytes(),
            store.catalog_path.stat().st_mtime_ns,
            store.path.read_bytes(),
            store.path.stat().st_mtime_ns,
        ) == before


# ---------------------------------------------------------------------------
# Recovering from failed cleanup of legacy output
# ---------------------------------------------------------------------------

class TestFirstLegacyCleanupRecovery:
    @pytest.fixture
    def failed_cleanup(self, tmp_path, monkeypatch, publication_failure):
        case = legacy_cleanup_case(tmp_path)
        return fail_first_cleanup(case, monkeypatch, publication_failure)

    @pytest.fixture
    def invalidated_cleanup(self, failed_cleanup):
        return invalidate_legacy_cleanup(failed_cleanup)

    @pytest.mark.parametrize("publication_failure", [False, True])
    def test_failed_first_cleanup_preserves_legacy_files_and_reports_publication_failure(
        self, failed_cleanup, publication_failure
    ):
        case = failed_cleanup
        error = catalog.ExportError if publication_failure else catalog.CatalogError

        assert isinstance(case.error, error)
        assert case.after_failure == case.before
        assert case.reached == ([case.store.path] if publication_failure else [])

    @pytest.mark.parametrize("publication_failure", [False, True])
    def test_invalidation_retains_cleanup_ownership_and_is_idempotent(
        self, invalidated_cleanup, publication_failure
    ):
        case = invalidated_cleanup
        entry = case.entry

        assert entry["source_hash"] is None
        assert entry["complete"] is False
        assert entry["records"] == {}
        assert entry["projects"] == {}
        assert set(entry.get("retained_records", {})) == {case.reference}
        assert (
            entry["retained_records"][case.reference]["block"]["project"]
            == OBSOLETE_PROJECT
        )
        assert case.records == {}
        assert case.result is None
        assert set(case.foreign_records) == {case.foreign}
        assert case.exported == case.store.sources
        assert case.after_repeat == case.stable

    @pytest.mark.parametrize("publication_failure", [False, True])
    def test_repair_removes_only_obsolete_legacy_output(
        self, invalidated_cleanup, publication_failure
    ):
        case = invalidated_cleanup

        case.store.replace_source(
            str(case.source), inventory.digest(case.source.read_bytes()), [], True
        )

        assert not case.metadata.parent.exists()
        assert case.foreign_metadata.is_file()
        assert all(
            (path.read_bytes(), path.stat().st_mtime_ns) == case.before[path]
            for path in case.paths
            if path.parent != case.metadata.parent
        )
        final = inventory.Inventory(case.root).sources[str(case.source)]
        assert final["complete"] is True
        assert final["records"] == {}
        assert "retained_records" not in final
