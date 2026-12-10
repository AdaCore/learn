"""Independent processes exercise catalog ownership and transaction boundaries."""

import copy
import json
import os
from pathlib import Path
import sqlite3
import sys

import pytest

from rst_code_example_pipeline import catalog, constants, inventory

from . import catalog_process_helpers as processes
from .catalog_test_fixtures import (
    _evidence,
    _published,
    _several_sources,
    _owned_file_state,
)
from .inventory_helpers import (
    INVENTORY_MESSAGE,
    all_bytes as _bytes,
    extract_cli as _extract_cli,
    program as _program,
    records as _records,
    run as _run,
    sha as _sha,
    write_record as _write_record,
)
from .catalog_helpers import legacy_store, replace_result_payload

SNAPSHOT_WORKER = processes.WORKERS / "catalog_snapshot.py"


# ---------------------------------------------------------------------------
# Concurrent catalog readers and writers
# ---------------------------------------------------------------------------

class TestConcurrentSnapshots:
    @pytest.mark.parametrize("order", [(0, 1), (1, 0)])
    @pytest.mark.parametrize(
        "operations",
        [
            ("update", "update"),
            ("update", "insert"),
            ("delete", "update"),
            ("delete", "insert"),
        ],
    )
    def test_stale_process_snapshots_preserve_scoped_insert_update_delete_union(
        self, tmp_path, operations, order
    ):
        store, values = _several_sources(tmp_path)
        initial = copy.deepcopy(store.catalog.sources()[0])
        outcomes = store.catalog.query_results()
        options = []

        for index, operation in enumerate(operations):
            source = values[index][0]
            option = {"operation": operation, "source": str(source)}
            if operation == "insert":
                source = tmp_path / "new 'é source.rst"
                source.write_text("New input.\n")
                reference, _, _ = _write_record(store.root, source, project="NewSource")
                record = store.record(reference, str(source))
                option = {
                    "operation": operation,
                    "source": str(source),
                    "entry": {
                        "source_hash": _sha(source.read_bytes()),
                        "complete": True,
                        "records": {reference: record},
                        "projects": inventory.project_fingerprints({reference: record}),
                    },
                }
            options.append(option)
        expected = copy.deepcopy(initial)

        for option in options:
            if option["operation"] == "delete":
                expected.pop(option["source"])
            elif option["operation"] == "insert":
                expected[option["source"]] = option["entry"]
            else:
                expected[option["source"]]["complete"] = False

        with processes.child(
            SNAPSHOT_WORKER, store.root, json.dumps(options[0])
        ) as first, processes.child(
            SNAPSHOT_WORKER, store.root, json.dumps(options[1])
        ) as second:
            children = [first, second]

            assert (
                processes.event(first)
                == processes.event(second)
                == {"event": "ready", "sources": sorted(initial)}
            )

            for index in order:
                processes.release(children[index])

                assert processes.event(children[index]) == {"event": "saved"}
                processes.finished(children[index])

        assert catalog.Catalog(store.root).sources()[0] == expected
        remaining = {
            reference for entry in expected.values() for reference in entry["records"]
        }

        assert store.catalog.query_results() == [
            row for row in outcomes if row["reference"] in remaining
        ]
        assert set(store.catalog.records()) == remaining
        assert json.loads(store.path.read_text())["sources"] == expected

    def test_stale_noop_process_does_not_rewrite_database_or_lose_intervening_change(
        self, tmp_path
    ):
        store, source, _, _, _, _ = _published(tmp_path)

        with processes.child(
            SNAPSHOT_WORKER,
            store.root,
            json.dumps({"operation": "noop", "source": str(source)}),
        ) as child:
            assert processes.event(child)["event"] == "ready"
            current = inventory.Inventory(store.root)
            current.sources[str(source)]["complete"] = False
            current.save()
            before = (
                store.catalog_path.read_bytes(),
                store.catalog_path.stat().st_mtime_ns,
                store.path.read_bytes(),
                store.path.stat().st_mtime_ns,
            )
            processes.release(child)

            assert processes.event(child) == {"event": "saved"}
            processes.finished(child)

        assert (
            store.catalog_path.read_bytes(),
            store.catalog_path.stat().st_mtime_ns,
            store.path.read_bytes(),
            store.path.stat().st_mtime_ns,
        ) == before
        assert inventory.Inventory(store.root).sources[str(source)]["complete"] is False

    def test_stale_same_source_process_reports_conflict_instead_of_overwriting(
        self, tmp_path
    ):
        store, source, _, _, _, _ = _published(tmp_path)
        first_options = {"operation": "update", "source": str(source)}
        second_options = {"operation": "digest", "source": str(source)}

        with processes.child(
            SNAPSHOT_WORKER, store.root, json.dumps(first_options)
        ) as first, processes.child(
            SNAPSHOT_WORKER, store.root, json.dumps(second_options)
        ) as second:
            assert (
                processes.event(first)["event"]
                == processes.event(second)["event"]
                == "ready"
            )
            processes.release(first)

            assert processes.event(first) == {"event": "saved"}
            processes.finished(first)
            processes.release(second)
            error = processes.event(second)

            assert error["event"] == "error"
            assert error["kind"] == "ConflictError"
            assert "reload" in error["message"]
            processes.finished(second, expected=1)
        current = inventory.Inventory(store.root).sources[str(source)]

        assert current["complete"] is False
        assert current["source_hash"] != "d" * 128

    def test_source_update_merges_a_new_summary_published_after_snapshot_load(
        self, tmp_path
    ):
        store, source, reference, _, _, result = _published(tmp_path)

        with processes.child(
            SNAPSHOT_WORKER,
            store.root,
            json.dumps({"operation": "update", "source": str(source)}),
        ) as child:
            assert processes.event(child)["event"] == "ready"
            token = store.catalog.token(reference)

            assert token is not None
            current = dict(result, timestamp=800.0, status_ok=False)
            store.catalog.publish(reference, current, token, current["fingerprint"])
            processes.release(child)

            assert processes.event(child) == {"event": "saved"}
            processes.finished(child)
        entry = inventory.Inventory(store.root).sources[str(source)]

        assert entry["complete"] is False
        assert entry["records"][reference]["check"]["timestamp"] == 800.0
        assert entry["records"][reference]["check"]["status_ok"] is False
        assert store.catalog.result(reference) == current


LOCK_HOLDER = processes.WORKERS / "catalog_file_lock.py"


LOCKED_SAVE = processes.WORKERS / "catalog_locked_save.py"


# ---------------------------------------------------------------------------
# Waiting for catalog locks
# ---------------------------------------------------------------------------

class TestCatalogLocks:
    def test_parallel_catalog_open_retries_sqlite_busy(self, tmp_path, monkeypatch):
        store, _, _, metadata, _, _ = _published(tmp_path)
        validate = catalog.Catalog._validate
        sleeps = []

        def busy_then_validate(value, connection):
            if len(sleeps) < 2:
                raise sqlite3.OperationalError("database is locked")
            return validate(value, connection)

        monkeypatch.setattr(catalog.Catalog, "_validate", busy_then_validate)
        monkeypatch.setattr(catalog.time, "sleep", sleeps.append)
        session = inventory.CheckSession(str(metadata), defer_inventory_for=store.root)

        assert session.token is not None
        assert sleeps == [5, 10]

    @pytest.mark.parametrize("contention", ["transient", "persistent"])
    def test_parallel_save_retries_busy_with_same_result(
        self, tmp_path, monkeypatch, contention
    ):
        store, _, reference, metadata, _, previous = _published(tmp_path)
        session = inventory.CheckSession(str(metadata), defer_inventory_for=store.root)
        result = session.load()
        assert result is not None
        result.timestamp += 1
        sleeps = []
        attempts = []
        publish = catalog.Catalog.publish

        def busy_then_publish(value, reference, result, *args, **kwargs):
            attempts.append(result)
            if contention == "persistent" or len(attempts) < 3:
                raise catalog.CatalogBusyError("Catalog writer lock timed out")
            return publish(value, reference, result, *args, **kwargs)

        monkeypatch.setattr(catalog.Catalog, "publish", busy_then_publish)
        monkeypatch.setattr(catalog.time, "sleep", sleeps.append)
        if contention == "persistent":
            with pytest.raises(catalog.CatalogBusyError, match="writer lock timed out"):
                session.save(result, result.fingerprint)
            assert store.catalog.result(reference) == previous
        else:
            session.save(result, result.fingerprint)
            saved = store.catalog.result(reference)
            assert saved is not None
            assert saved["timestamp"] == result.timestamp

        retry_count = 5 if contention == "persistent" else 2
        assert len(attempts) == retry_count + 1
        assert all(value is attempts[0] for value in attempts)
        assert sleeps == [5, 10, 20, 40, 80][:retry_count]

    @pytest.mark.parametrize("checking_mode, milliseconds", [
        ("inline", 1000), ("parallel", 5000), ("other_catalog", 1000),
    ])
    def test_check_session_configures_sqlite_wait_for_its_parallel_catalog(
        self, tmp_path, checking_mode, milliseconds
    ):
        store, _, _, metadata, _, _ = _published(tmp_path)
        roots = {"inline": None, "parallel": store.root, "other_catalog": tmp_path}
        session = inventory.CheckSession(str(metadata), defer_inventory_for=roots[checking_mode])
        assert session.catalog is not None

        with session.catalog._connection() as connection:
            assert connection.execute("PRAGMA busy_timeout").fetchone()[0] == milliseconds

    @pytest.mark.parametrize("release_before_deadline", [False, True])
    def test_writer_lock_really_contends_and_is_bounded(
        self, tmp_path, release_before_deadline
    ):
        store, source, _, _, _, _ = _published(tmp_path)
        original = store.catalog.sources()[0]
        lock = store.catalog_path.with_name("catalog.lock")

        with processes.child(LOCK_HOLDER, lock) as holder:
            assert processes.event(holder) == {"event": "holding"}

            with processes.child(LOCKED_SAVE, store.root, source) as writer:
                assert processes.event(writer) == {"event": "contended"}
                if release_before_deadline:
                    processes.release(holder, "release")

                    assert processes.event(holder) == {"event": "released"}
                    assert processes.event(writer) == {"event": "saved"}
                    processes.finished(writer)
                else:
                    error = processes.event(writer, timeout=5)

                    assert error["event"] == "error"
                    assert "lock timed out" in error["message"]
                    processes.finished(writer, expected=1)

                    assert store.catalog.sources()[0] == original
                    processes.release(holder, "release")

                    assert processes.event(holder) == {"event": "released"}
            processes.finished(holder)
        if release_before_deadline:
            assert (
                inventory.Inventory(store.root).sources[str(source)]["complete"]
                is False
            )
        else:
            current = inventory.Inventory(store.root)
            current.sources[str(source)]["complete"] = False
            current.save()

            assert (
                inventory.Inventory(store.root).sources[str(source)]["complete"]
                is False
            )

    def test_sqlite_busy_error_does_not_fall_back_to_json(self, tmp_path):
        script = processes.WORKERS / "catalog_sqlite_lock.py"
        store, source, _, _, _, _ = _published(tmp_path)
        before = store.catalog.sources()
        exported = store.path.read_bytes()

        with processes.child(script, store.catalog_path) as holder:
            assert processes.event(holder) == {"event": "holding"}
            assert catalog.Catalog(store.root).sources() == before
            current = inventory.Inventory(store.root)
            current.sources[str(source)]["complete"] = False

            with pytest.raises(catalog.CatalogError, match="database is locked"):
                current.save()

            assert store.catalog.sources() == before
            assert store.path.read_bytes() == exported
            processes.release(holder, "release")

            assert processes.event(holder) == {"event": "released"}
            processes.finished(holder)


# ---------------------------------------------------------------------------
# Exporting committed catalog state
# ---------------------------------------------------------------------------

class TestPostcommitExports:
    @pytest.mark.parametrize("target", ["inventory", "result"])
    def test_failed_result_export_leaves_committed_evidence_regenerable(
        self, tmp_path, monkeypatch, target
    ):
        store, source, reference, metadata, _, old = _published(tmp_path)
        result_path = metadata.with_name(constants.BLOCK_CHECKS_FILENAME)
        before_inventory = store.path.read_bytes()
        before_result = result_path.read_bytes()
        fresh = dict(old, timestamp=800.0, status_ok=False)
        token = store.catalog.token(reference)

        assert token is not None
        expected = store.path if target == "inventory" else result_path
        original = catalog._atomic_json
        reached = []

        def denied(path, value):
            if path == expected:
                reached.append(path)
                raise OSError("compatible export denied")
            return original(path, value)

        with monkeypatch.context() as patch:
            patch.setattr(catalog, "_atomic_json", denied)

            with pytest.raises(catalog.ExportError, match="committed"):
                store.catalog.publish(reference, fresh, token, fresh["fingerprint"])

        assert reached == [expected]
        assert catalog.Catalog(store.root).result(reference) == fresh
        assert result_path.read_bytes() == before_result
        if target == "inventory":
            assert store.path.read_bytes() == before_inventory
        else:
            assert (
                json.loads(store.path.read_text())["sources"][str(source)]["records"][
                    reference
                ]["check"]["timestamp"]
                == 800.0
            )
        regenerated = processes.run(
            [
                sys.executable,
                "-m",
                "rst_code_example_pipeline.catalog",
                "--build-dir",
                str(store.root),
                "--export",
            ],
        )

        assert regenerated.returncode == 0, regenerated.stdout + regenerated.stderr
        assert json.loads(result_path.read_text()) == fresh
        assert (
            json.loads(store.path.read_text())["sources"] == store.catalog.sources()[0]
        )


HOT_WRITER = processes.WORKERS / "catalog_hot_writer.py"


# ---------------------------------------------------------------------------
# Recovering interrupted catalog transactions
# ---------------------------------------------------------------------------

class TestInterruptedTransactions:
    def test_hot_journal_is_visible_until_existing_database_writable_recovery(
        self, tmp_path
    ):
        import sqlite3
        from contextlib import closing

        store, _, reference, _, _, result = _published(tmp_path)
        original = store.catalog.sources()
        exported = (store.path.read_bytes(), store.path.stat().st_mtime_ns)

        with processes.child(HOT_WRITER, store.catalog_path) as writer:
            spilled = processes.event(writer)

            assert spilled["event"] == "spilled"
            assert spilled["bytes"] > 512
            assert spilled["magic"] == "d9d505f920a163d7"
            writer.kill()

            assert writer.wait(timeout=10) != 0

        with pytest.raises(catalog.CatalogError, match="readonly"):
            catalog.Catalog(store.root)
        failed = processes.run(
            [
                sys.executable,
                "-m",
                "rst_code_example_pipeline.catalog",
                "--build-dir",
                str(store.root),
                "--export",
            ],
        )

        assert failed.returncode == 1
        assert "readonly" in failed.stderr
        assert "Traceback" not in failed.stdout + failed.stderr
        assert (store.path.read_bytes(), store.path.stat().st_mtime_ns) == exported

        with closing(
            sqlite3.connect(store.catalog_path.as_uri() + "?mode=rw", uri=True)
        ) as connection:
            assert connection.execute("PRAGMA integrity_check").fetchall() == [("ok",)]
            assert connection.execute(
                "SELECT COUNT(*),MIN(substr(data,1,1)),MAX(substr(data,1,1)) FROM crash_spill"
            ).fetchone() == (128, b"A", b"A")
        restored = catalog.Catalog(store.root)

        assert restored.sources() == original
        assert restored.result(reference) == result
        restored.regenerate_exports()

        assert json.loads(store.path.read_text())["sources"] == original[0]
        assert not store.catalog_path.with_name(
            store.catalog_path.name + "-journal"
        ).exists()


DELAYED_CHECKER = processes.WORKERS / "catalog_delayed_checker.py"


# ---------------------------------------------------------------------------
# Rejecting results after their source changes
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestLateInstalledChecking:
    @pytest.mark.parametrize("change", ["replace", "invalidate", "delete"])
    def test_actual_completed_checker_cannot_publish_after_owner_revision_changes(
        self, tmp_path, change
    ):
        source, other, build = (
            tmp_path / processes.LESSON_NAME,
            tmp_path / processes.OTHER_SOURCE_NAME,
            tmp_path / processes.BUILD_NAME,
        )
        source.write_text(processes.generation_lesson(0))
        other.write_text(_program("Unrelated", result=1))
        _extract_cli(source, build)
        _extract_cli(other, build)
        metadata = next(
            path for path, block in _records(build, source) if "run" in block.buttons
        )
        unrelated = _records(build, other)[0][0]

        assert _run("check-block", unrelated, cwd=tmp_path).returncode == 1
        before_unrelated = copy.deepcopy(inventory.Inventory(build).sources[str(other)])
        unrelated_bytes = _bytes(unrelated.parent)
        reference = metadata.relative_to(build).as_posix()
        replacement = metadata
        replacement_reference = reference
        replacement_bytes = {}

        with processes.paused_checker(metadata, cwd=tmp_path) as delayed:
            delayed.wait_for_tools()

            assert (
                "generation=0" in metadata.with_name(processes.RUN_LOG_NAME).read_text()
            )
            # Tool execution has finished; this barrier isolates result publication.
            if change == "replace":
                source.write_text(processes.generation_lesson(1))
                _extract_cli(source, build)

                replacement = next(
                    path
                    for path, block in _records(build, source)
                    if "run" in block.buttons
                )
                assert replacement != metadata
                assert not metadata.parent.exists()
                replacement_reference = replacement.relative_to(build).as_posix()
                replacement_bytes = _bytes(replacement.parent)
            elif change == "invalidate":
                inventory.Inventory(build).invalidate_source(str(source))
            else:
                inventory.Inventory(build).remove_source(str(source))
            current = copy.deepcopy(catalog.Catalog(build).sources()[0])
            delayed.release()
            stdout, stderr = delayed.process.communicate(
                timeout=processes.BARRIER_TIMEOUT
            )

            assert delayed.process.returncode == 1
            assert "replaced or removed" in stdout + stderr
            assert "Traceback" not in stdout + stderr
            assert catalog.Catalog(build).sources()[0] == current
            assert catalog.Catalog(build).result(reference) is None
            assert inventory.Inventory(build).sources[str(other)] == before_unrelated
            assert _bytes(unrelated.parent) == unrelated_bytes
            if change == "replace":
                assert _bytes(replacement.parent) == replacement_bytes
                assert catalog.Catalog(build).result(replacement_reference) is None
                checked = _run("check-block", replacement, cwd=tmp_path)

                assert checked.returncode == 1
                assert (
                    "generation=1"
                    in replacement.with_name(processes.RUN_LOG_NAME).read_text()
                )
                actual = catalog.Catalog(build).result(replacement_reference)

                assert actual is not None
                assert actual["status_ok"] is False
            elif change == "delete":
                assert not metadata.exists()
                assert str(source) not in catalog.Catalog(build).source_names()


# ---------------------------------------------------------------------------
# Export and validation failures in installed commands
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestInstalledExportAndErrorBoundaries:
    def test_real_check_export_failure_regenerates_without_another_compiler_run(
        self, tmp_path
    ):
        source, build = (
            tmp_path / processes.LESSON_NAME,
            tmp_path / processes.BUILD_NAME,
        )
        source.write_text(_program())
        _extract_cli(source, build)
        metadata, _ = _records(build)[0]
        script = processes.WORKERS / "catalog_fail_export.py"
        checked = processes.run(
            [sys.executable, script, str(metadata)],
            cwd=tmp_path,
        )

        assert checked.returncode == 1
        assert "committed" in checked.stdout
        assert "checking export denied" in checked.stdout
        assert "Traceback" not in checked.stdout + checked.stderr
        store = catalog.Catalog(build)
        reference = metadata.relative_to(build).as_posix()
        result = store.result(reference)

        assert result is not None
        assert result["status_ok"] is True
        assert result["checks"]["BUILD"]["returncode"] == 0
        assert result["checks"]["RUN"]["status_ok"] is True
        assert (
            INVENTORY_MESSAGE in metadata.with_name(processes.RUN_LOG_NAME).read_text()
        )
        assert not metadata.with_name(constants.BLOCK_CHECKS_FILENAME).exists()
        evidence = {
            p: (p.read_bytes(), p.stat().st_mtime_ns)
            for p in metadata.parent.iterdir()
            if p.is_file()
        }
        regenerated = processes.run(
            [
                sys.executable,
                "-m",
                "rst_code_example_pipeline.catalog",
                "--build-dir",
                str(build),
                "--export",
            ],
        )

        assert regenerated.returncode == 0, regenerated.stdout + regenerated.stderr
        assert (
            json.loads(metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_text())
            == result
        )
        warm = _run("check-block", metadata, "--verbose", cwd=tmp_path)

        assert warm.returncode == 0
        assert "already checked" in warm.stdout
        assert store.result(reference) == result
        assert {p: (p.read_bytes(), p.stat().st_mtime_ns) for p in evidence} == evidence

    def test_malformed_canonical_result_is_error_before_compile_not_a_cache_miss(
        self, tmp_path, monkeypatch
    ):
        calls = processes.counted_compiler(tmp_path, monkeypatch)
        source, build = (
            tmp_path / processes.LESSON_NAME,
            tmp_path / processes.BUILD_NAME,
        )
        source.write_text(_program())
        _extract_cli(source, build)
        metadata, _ = _records(build)[0]
        checked = _run("check-block", metadata, cwd=tmp_path)

        assert checked.returncode == 0, checked.stdout + checked.stderr
        previous_calls = calls.read_bytes()

        assert previous_calls
        store = catalog.Catalog(build)
        reference = metadata.relative_to(build).as_posix()
        malformed = store.result(reference)

        assert malformed is not None
        malformed["checks"]["BUILD"]["returncode"] = "not an integer"
        replace_result_payload(store, reference, malformed)
        before = {
            p: (p.read_bytes(), p.stat().st_mtime_ns)
            for p in metadata.parent.iterdir()
            if p.is_file()
        }
        failed = _run("check-block", metadata, "--verbose", cwd=tmp_path)

        assert failed.returncode == 1
        assert "Invalid catalog phase evidence: BUILD" in failed.stdout
        assert "Traceback" not in failed.stdout + failed.stderr
        assert calls.read_bytes() == previous_calls
        assert {p: (p.read_bytes(), p.stat().st_mtime_ns) for p in before} == before


# ---------------------------------------------------------------------------
# Reusing saved raw check results
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestInstalledRawWarmEvidence:
    def test_optional_legacy_field_stays_absent_after_actual_warm_check(self, tmp_path):
        source, build = (
            tmp_path / processes.LESSON_NAME,
            tmp_path / processes.BUILD_NAME,
        )
        source.write_text(_program())
        _extract_cli(source, build)
        metadata, _ = _records(build)[0]
        checked = _run("check-block", metadata, cwd=tmp_path)

        assert checked.returncode == 0, checked.stdout + checked.stderr
        reference = metadata.relative_to(build).as_posix()
        store = inventory.Inventory(build)
        result = store.catalog.result(reference)

        assert result is not None
        assert result["checks"]["BUILD"]["cmdline"] is not None
        # Keep the optional legacy phase field absent, with enough diagnostic
        # evidence from the actual check to be eligible for reuse.
        result = {**processes.legacy_result(result), "diagnostics": result["diagnostics"]}
        legacy_store(store)
        metadata.with_name(constants.BLOCK_CHECKS_FILENAME).write_text(
            json.dumps(result)
        )
        adopted = inventory.Inventory(build)
        adopted.adopt_legacy()

        assert adopted.catalog.result(reference) == result
        watched = [
            adopted.catalog_path,
            adopted.path,
            *[p for p in metadata.parent.iterdir() if p.is_file()],
        ]
        before = {p: (p.read_bytes(), p.stat().st_mtime_ns) for p in watched}
        warm = _run("check-block", metadata, "--verbose", cwd=tmp_path)

        assert warm.returncode == 0
        assert "already checked" in warm.stdout
        assert adopted.catalog.result(reference) == result
        assert {p: (p.read_bytes(), p.stat().st_mtime_ns) for p in watched} == before


# ---------------------------------------------------------------------------
# Coordinating parent and child catalog writers
# ---------------------------------------------------------------------------

class TestParentWriterContention:
    @pytest.mark.parametrize("release_before_deadline", [False, True])
    def test_calling_writer_observes_real_process_lock_and_closes_its_descriptor(
        self, tmp_path, monkeypatch, release_before_deadline
    ):
        import errno

        store, source, _, _, _, _ = _published(tmp_path)
        current = inventory.Inventory(store.root)
        current.sources[str(source)]["complete"] = False
        before = store.catalog.sources()
        original = catalog.fcntl.flock
        contended = []

        with processes.child(
            LOCK_HOLDER, store.catalog_path.with_name("catalog.lock")
        ) as holder:
            assert processes.event(holder) == {"event": "holding"}

            def observed(descriptor, operation):
                try:
                    return original(descriptor, operation)
                except BlockingIOError:
                    if not contended:
                        contended.append(descriptor)
                        if release_before_deadline:
                            processes.release(holder, "release")

                            assert processes.event(holder) == {"event": "released"}
                    raise

            with monkeypatch.context() as patch:
                patch.setattr(catalog.fcntl, "flock", observed)
                if release_before_deadline:
                    current.save()
                else:
                    with pytest.raises(catalog.CatalogError, match="lock timed out"):
                        current.save()

            assert len(contended) == 1

            with pytest.raises(OSError) as closed:
                os.fstat(contended[0])

            assert closed.value.errno == errno.EBADF
            if not release_before_deadline:
                assert store.catalog.sources() == before
                processes.release(holder, "release")

                assert processes.event(holder) == {"event": "released"}
            processes.finished(holder)
        if not release_before_deadline:
            current.save()

        assert inventory.Inventory(store.root).sources[str(source)]["complete"] is False


# ---------------------------------------------------------------------------
# Rejecting invalid catalog state before invoking tools
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestCanonicalFailureBeforeToolExecution:
    def test_retired_result_is_reported_by_parent_checker_without_rebuilding_or_falling_back(
        self, tmp_path, monkeypatch, capsys
    ):
        import sqlite3
        from rst_code_example_pipeline import check_code_block

        source, build = (
            tmp_path / processes.LESSON_NAME,
            tmp_path / processes.BUILD_NAME,
        )
        source.write_text(_program())
        _extract_cli(source, build)
        metadata, _ = _records(build)[0]
        actual = _run("check-block", metadata, cwd=tmp_path)

        assert actual.returncode == 0, actual.stdout + actual.stderr
        reference = metadata.relative_to(build).as_posix()
        store = catalog.Catalog(build)

        with sqlite3.connect(store.path) as connection:
            connection.execute(
                "UPDATE results SET generation=generation+1 WHERE reference=?",
                (os.fsencode(reference),),
            )
        physical = {
            path: (path.read_bytes(), path.stat().st_mtime_ns)
            for path in metadata.parent.iterdir()
            if path.is_file()
        }
        before = store.path.read_bytes()
        aliases = processes.selected_aliases()
        monkeypatch.chdir(tmp_path)

        assert check_code_block.check_code_block_json(str(metadata)) is True
        assert Path.cwd() == tmp_path
        assert "retired record" in capsys.readouterr().out
        assert store.path.read_bytes() == before
        assert {
            path: (path.read_bytes(), path.stat().st_mtime_ns) for path in physical
        } == physical
        assert processes.selected_aliases() == aliases


# ---------------------------------------------------------------------------
# Rejecting old processes after source recreation
# ---------------------------------------------------------------------------

class TestDeletedAndRecreatedSourceProcesses:
    @pytest.mark.parametrize("operation", ["snapshot", "session"])
    @pytest.mark.parametrize("cycles", [1, 3])
    def test_old_process_cannot_publish_after_current_source_was_recreated(
        self, tmp_path, operation, cycles
    ):
        store, values = _several_sources(tmp_path)
        source, reference, metadata, _, _ = values[0]
        unrelated = copy.deepcopy(store.catalog.sources([str(values[1][0])]))
        script = processes.WORKERS / "catalog_stale_owner.py"

        with processes.child(script, store.root, source, metadata, operation) as old:
            assert processes.event(old) == {"event": "ready"}

            for cycle in range(cycles):
                inventory.Inventory(store.root).remove_source(str(source))
                query = processes.WORKERS / "catalog_removed_query.py"
                removed = processes.run(
                    [sys.executable, query, str(store.root), str(source), reference],
                )

                assert removed.returncode == 0, removed.stdout + removed.stderr
                assert json.loads(removed.stdout) == [[{}, {}], {}, None, None]
                assert str(source) not in json.loads(store.path.read_text())["sources"]
                recreated, _, block = _write_record(store.root, source)

                assert recreated == reference
                if operation == "snapshot":
                    source.write_text("Recreated source revision {}.\n".format(cycle))
                store = inventory.Inventory(store.root)
                store.replace_source(
                    str(source), _sha(source.read_bytes()), [reference], True
                )
                token = store.catalog.token(reference)

                assert token is not None
                fresh = _evidence(block, status=False, timestamp=900.0 + cycle)
                store.catalog.publish(reference, fresh, token, fresh["fingerprint"])
            before = (
                store.catalog.sources(),
                store.catalog.result(reference),
                store.catalog_path.read_bytes(),
                store.path.read_bytes(),
                metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_bytes(),
            )
            processes.release(old)
            event = processes.event(old)

            assert event["event"] == "retired", event
            processes.finished(old)

            assert (
                store.catalog.sources(),
                store.catalog.result(reference),
                store.catalog_path.read_bytes(),
                store.path.read_bytes(),
                metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_bytes(),
            ) == before

        assert store.catalog.sources([str(values[1][0])]) == unrelated
        assert inventory.Inventory(store.root).sources[str(source)]["source_hash"] == _sha(
            source.read_bytes()
        )


# ---------------------------------------------------------------------------
# Protecting newer output from stale cleanup processes
# ---------------------------------------------------------------------------

class TestGuardedCleanupProcesses:
    @pytest.mark.parametrize("operation", ["remove", "replace"])
    @pytest.mark.parametrize("revision", ["recreated", "updated"])
    def test_stale_cleanup_process_preserves_every_newer_file_and_result(
        self, tmp_path, operation, revision
    ):
        store, values = _several_sources(tmp_path)
        source, reference, metadata, block, _ = values[0]
        script = processes.WORKERS / "catalog_guarded_cleanup.py"

        with processes.child(script, store.root, source, operation) as old:
            assert processes.event(old) == {"event": "ready"}
            if revision == "recreated":
                inventory.Inventory(store.root).remove_source(str(source))
                new_reference, _, block = _write_record(store.root, source)

                assert new_reference == reference
            else:
                source.write_text("Newer input belongs to the current owner.\n")
                (metadata.parent / "main.c").write_text(
                    "/* Current output must survive. */\n"
                )
            current = inventory.Inventory(store.root)
            current.replace_source(
                str(source), _sha(source.read_bytes()), [reference], True
            )
            token = current.catalog.token(reference)

            assert token is not None
            raw = _evidence(block, status=False, timestamp=900.0)
            current.catalog.publish(reference, raw, token, raw["fingerprint"])
            files = _owned_file_state(current)
            before = (
                current.catalog.sources(),
                current.catalog.query_results(),
                current.path.read_bytes(),
            )
            processes.release(old)
            event = processes.event(old)

            assert event["event"] == "retired", event
            processes.finished(old)

            assert _owned_file_state(current) == files
            assert (
                current.catalog.sources(),
                current.catalog.query_results(),
                current.path.read_bytes(),
            ) == before
        script = processes.WORKERS / "catalog_reference_query.py"
        reopened = processes.run(
            [sys.executable, script, str(store.root), reference],
        )

        assert reopened.returncode == 0, reopened.stdout + reopened.stderr
        assert json.loads(reopened.stdout) == [
            current.catalog.records(references=[reference]),
            raw,
        ]
