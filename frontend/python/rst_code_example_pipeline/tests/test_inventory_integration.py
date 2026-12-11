"""Installed selections and persistent inventory have different lifetimes."""

import copy
import hashlib
import json
import os
from pathlib import Path
import sqlite3

import pytest

from rst_code_example_pipeline import (
    blocks,
    check_code_block,
    check_projects,
    constants,
)
from rst_code_example_pipeline import extract_projects as ep, inventory
from rst_code_example_pipeline.checks import BlockCheck
from .catalog_helpers import legacy_store, replace_result_payload
from .inventory_helpers import (
    BUILD_NAME,
    INVENTORY_MESSAGE,
    replace_with_legacy_owner,
    SOURCE_NAME,
    program as _program,
    run as _run,
    extract_cli as _extract_cli,
    records as _records,
    all_bytes as _bytes,
    entry as _entry,
)
from .identity_helpers import (
    LESSON_NAME,
    PROJECT_NAME,
    RUN_LOG_NAME,
    SELECTION_NAME,
    WARM_CHECK_MESSAGE,
    section as _section,
)


# ---------------------------------------------------------------------------
# Recording actual checking results and times
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestInventoryInstalledChecking:
    @pytest.mark.parametrize("language", ["ada", "c"])
    def test_extraction_never_invents_check_success_and_warm_reuse_keeps_actual_time(
        self, tmp_path, language
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        selection = build / SELECTION_NAME
        source.write_text(_program(language=language))
        _extract_cli(source, build, selection)
        path, block = _records(build)[0]
        reference = path.relative_to(build).as_posix()

        assert _entry(build, source)["records"][reference]["check"] is None
        assert not (path.parent / constants.BLOCK_CHECKS_FILENAME).exists()

        first = _run("check-code", "--extracted_projects", selection, cwd=tmp_path)

        assert first.returncode == 0, first.stdout + first.stderr

        actual = BlockCheck.from_json_file(
            str(path.parent / constants.BLOCK_CHECKS_FILENAME)
        )

        assert actual is not None
        assert actual.status_ok is True

        summary = _entry(build, source)["records"][reference]["check"]

        assert summary["timestamp"] == actual.timestamp
        assert summary["fingerprint"] == actual.fingerprint
        assert summary["last_successful"] == {
            "timestamp": actual.timestamp,
            "fingerprint": actual.fingerprint,
        }
        assert (
            json.loads(selection.read_text())["sources"][str(source)]["records"][
                reference
            ]["check"]
            == summary
        )

        evidence = _bytes(path.parent)
        state_bytes = inventory.Inventory(build).path.read_bytes()
        for extract in (False, True):
            if extract:
                _extract_cli(source, build, selection)

            warm = _run(
                "check-code",
                "--extracted_projects",
                selection,
                "--verbose",
                cwd=tmp_path,
            )

            assert warm.returncode == 0
            assert warm.stdout.count(WARM_CHECK_MESSAGE) == 1
            assert _entry(build, source)["records"][reference]["check"] == summary
            assert inventory.Inventory(build).path.read_bytes() == state_bytes
            assert _bytes(path.parent) == evidence

        forced = _run(
            "check-code",
            "--extracted_projects",
            selection,
            "--force",
            "--verbose",
            cwd=tmp_path,
        )

        assert forced.returncode == 0
        assert WARM_CHECK_MESSAGE not in forced.stdout

        fresh = BlockCheck.from_json_file(
            str(path.parent / constants.BLOCK_CHECKS_FILENAME)
        )

        assert fresh is not None
        assert fresh.timestamp > actual.timestamp
        assert (
            _entry(build, source)["records"][reference]["check"]["timestamp"]
            == fresh.timestamp
        )

    def test_failed_actual_check_retains_explicit_historical_success_only(
        self, tmp_path
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        source.write_text(_program())
        _extract_cli(source, build)

        assert _run("check-code", "--build-dir", build, cwd=tmp_path).returncode == 0

        path, _ = _records(build)[0]
        reference = path.relative_to(build).as_posix()
        successful = _entry(build, source)["records"][reference]["check"]
        (path.parent / SOURCE_NAME).write_text("int main(void) { return 1; }\n")
        failed = _run("check-code", "--build-dir", build, cwd=tmp_path)

        assert failed.returncode == 1, failed.stdout + failed.stderr

        actual = BlockCheck.from_json_file(
            str(path.parent / constants.BLOCK_CHECKS_FILENAME)
        )
        failure = _entry(build, source)["records"][reference]["check"]

        assert actual is not None
        assert failure["status_ok"] is False
        assert failure["fingerprint"] == actual.fingerprint != successful["fingerprint"]
        assert failure["timestamp"] == actual.timestamp
        assert failure["last_successful"] == successful["last_successful"]

        before = inventory.Inventory(build).path.read_bytes()
        warm = _run("check-code", "--build-dir", build, "--verbose", cwd=tmp_path)

        assert warm.returncode == 1
        assert WARM_CHECK_MESSAGE in warm.stdout
        assert inventory.Inventory(build).path.read_bytes() == before

    @pytest.mark.parametrize("mode", ["no_check", "syntax_only"])
    def test_nonbuilding_modes_record_only_checks_that_really_happened(
        self, tmp_path, mode
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        source.write_text(
            _section(
                "procedure Main is begin null; end Main;",
                language="ada",
                button="no_button",
                classes="ada-nocheck" if mode == "no_check" else "ada-syntax-only",
            )
        )
        _extract_cli(source, build)
        checked = _run("check-code", "--build-dir", build, cwd=tmp_path)

        assert checked.returncode == 0, checked.stdout + checked.stderr

        path, _ = _records(build)[0]
        summary = _entry(build, source)["records"][path.relative_to(build).as_posix()][
            "check"
        ]
        if mode == "no_check":
            assert summary is None
            assert not (path.parent / constants.BLOCK_CHECKS_FILENAME).exists()
        else:
            actual = BlockCheck.from_json_file(
                str(path.parent / constants.BLOCK_CHECKS_FILENAME)
            )

            assert actual is not None
            assert set(actual.checks) == {"SYNTAX"}
            assert summary["timestamp"] == actual.timestamp
            assert summary["status_ok"] is True

    @pytest.mark.parametrize("storage", ["canonical", "legacy"])
    def test_missing_saved_timestamp_cannot_advance_success_time_without_actual_checking(
        self, tmp_path, storage
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        source.write_text(_program())
        _extract_cli(source, build)

        assert _run("check-code", "--build-dir", build, cwd=tmp_path).returncode == 0

        path, _ = _records(build)[0]
        reference = path.relative_to(build).as_posix()
        saved_time = _entry(build, source)["records"][reference]["check"]["timestamp"]
        log_time = (path.parent / RUN_LOG_NAME).stat().st_mtime_ns
        result_path = path.parent / constants.BLOCK_CHECKS_FILENAME
        result = json.loads(result_path.read_text())
        result.pop("timestamp")
        store = inventory.Inventory(build)
        if storage == "legacy":
            legacy_store(store)
            result_path.write_text(json.dumps(result))
        else:
            replace_result_payload(store.catalog, reference, result)
            missing_time = store.catalog.result(reference)

            assert missing_time is not None
            assert "timestamp" not in missing_time

        checked = _run("check-code", "--build-dir", build, "--verbose", cwd=tmp_path)

        assert checked.returncode == 0, checked.stdout + checked.stderr

        summary = _entry(build, source)["records"][reference]["check"]
        if WARM_CHECK_MESSAGE in checked.stdout:
            assert (path.parent / RUN_LOG_NAME).stat().st_mtime_ns == log_time
            assert (
                summary is None or summary["timestamp"] == saved_time
            ), "a warm hit cannot fabricate an actual successful-check time"
        else:
            assert (path.parent / RUN_LOG_NAME).stat().st_mtime_ns != log_time
            assert summary["timestamp"] >= saved_time


# ---------------------------------------------------------------------------
# Updating source inventories across extraction runs
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestPersistentSourceLifetime:
    def test_new_run_selection_preserves_unrelated_inventory_and_old_selection_bytes(
        self, tmp_path
    ):
        source, other, build = (
            tmp_path / "first.rst",
            tmp_path / "second.rst",
            tmp_path / BUILD_NAME,
        )
        old_selection, current = (
            build / "selected_earlier.json",
            build / "selected_current.json",
        )
        source.write_text(_program(result=1))
        other.write_text(_program())
        first = _run(
            "extract-code",
            "--build-dir",
            build,
            "--extracted_projects",
            old_selection,
            source,
            other,
            cwd=tmp_path,
        )

        assert first.returncode == 0, first.stdout + first.stderr
        assert (
            _run(
                "check-code", "--extracted_projects", old_selection, cwd=tmp_path
            ).returncode
            == 1
        )

        path, _ = _records(build, source)[0]
        retained = _bytes(path.parent)
        inventory_entry = copy.deepcopy(_entry(build, source))
        old_bytes = old_selection.read_bytes()
        _extract_cli(other, build, current)
        selected = ep.ProjectsList.from_json_file(str(current))

        assert selected is not None
        assert selected.sources is not None
        assert set(selected.sources) == {str(other)}
        assert _entry(build, source) == inventory_entry
        assert _bytes(path.parent) == retained
        assert old_selection.read_bytes() == old_bytes

        checked = _run("check-code", "--extracted_projects", current, cwd=tmp_path)

        assert checked.returncode == 0, checked.stdout + checked.stderr
        assert _bytes(path.parent) == retained
        assert old_selection.read_bytes() == old_bytes

    def test_source_byte_identity_changes_across_prose_and_line_endings_without_false_check_time(
        self, tmp_path
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        original = _program()
        source.write_bytes(original.encode())
        _extract_cli(source, build)

        assert _run("check-code", "--build-dir", build, cwd=tmp_path).returncode == 0

        path, block = _records(build)[0]
        first = copy.deepcopy(_entry(build, source))
        reference = path.relative_to(build).as_posix()
        for contents in (original.replace("\n", "\r\n"), "Moved prose.\n\n" + original):
            source.write_bytes(contents.encode())
            _extract_cli(source, build)
            current = _entry(build, source)

            assert (
                current["source_hash"]
                == hashlib.sha512(source.read_bytes()).hexdigest()
                != first["source_hash"]
            )
            assert (
                current["records"][reference]["fingerprint"]
                == first["records"][reference]["fingerprint"]
            )
            assert (
                current["records"][reference]["check"]
                == first["records"][reference]["check"]
            )
            assert _records(build)[0][1].text_hash_short == block.text_hash_short

            checked = _run(
                "check-code", "--build-dir", build, "--verbose", cwd=tmp_path
            )

            assert checked.returncode == 0
            assert WARM_CHECK_MESSAGE in checked.stdout

    def test_renamed_then_zero_code_source_reconciles_prior_projects_only(
        self, tmp_path
    ):
        source, other, build = (
            tmp_path / LESSON_NAME,
            tmp_path / "other.rst",
            tmp_path / BUILD_NAME,
        )
        selection = build / "selection.json"
        source.write_text(_program("Old", result=1))
        other.write_text(_program("Old"))
        _extract_cli(source, build)
        _extract_cli(other, build)

        assert _run("check-code", "--build-dir", build, cwd=tmp_path).returncode == 1

        old_path, _ = _records(build, source)[0]
        foreign_path, _ = _records(build, other)[0]
        foreign = _bytes(foreign_path.parent)
        foreign_entry = copy.deepcopy(_entry(build, other))
        source.write_text(_program("New"))
        _extract_cli(source, build, selection)

        assert not old_path.parent.exists()

        renamed_path, _ = _records(build, source)[0]

        assert _entry(build, source)["projects"].keys() == {"New"}
        assert (
            _run(
                "check-code", "--extracted_projects", selection, cwd=tmp_path
            ).returncode
            == 0
        )

        source.write_text("A valid source with no supported code blocks.\n")
        _extract_cli(source, build, selection)

        assert not renamed_path.parent.exists()
        assert not _records(build, source)
        assert _entry(build, source)["complete"] is True
        assert _entry(build, source)["records"] == {}
        assert _entry(build, source)["projects"] == {}

        selected = ep.ProjectsList.from_json_file(str(selection))

        assert selected is not None
        assert selected.projects == {}
        assert selected.records == {str(source): []}
        assert (
            _run(
                "check-code", "--extracted_projects", selection, cwd=tmp_path
            ).returncode
            == 0
        )
        assert _bytes(foreign_path.parent) == foreign
        assert _entry(build, other) == foreign_entry

    def test_partial_selection_cannot_certify_whole_source_even_when_retaining_old_outputs(
        self, tmp_path
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        selection = build / "selection.json"
        declaration = _section(
            "!values.h\n#define VALUE 1", button="no_button", classes="c-nocheck"
        )
        client = _section(
            '!main.c\n#include "values.h"\nint main(void) { return VALUE == 1 ? 0 : 1; }'
        )
        source.write_text(declaration + client)
        _extract_cli(source, build, selection)
        records = _records(build)

        assert _entry(build, source)["complete"] is True
        assert len(records) == 2

        untouched = _bytes(records[0][0].parent)
        _extract_cli(
            source, build, selection, "--code-block-at", records[-1][1].line_start + 1
        )

        assert _entry(build, source)["complete"] is False
        assert len(_entry(build, source)["records"]) == 2
        assert (
            len(json.loads(selection.read_text())["sources"][str(source)]["records"])
            == 1
        )

        source.write_text("Changed prose.\n\n" + declaration + client)
        _extract_cli(
            source, build, selection, "--code-block-at", records[-1][1].line_start + 3
        )

        assert _entry(build, source)["complete"] is False
        verified = _entry(build, source)["records"]
        assert set(verified) == {path.relative_to(build).as_posix() for path, _ in records}
        refreshed = _bytes(records[0][0].parent)
        metadata_path = records[0][0]
        metadata = json.loads(refreshed.pop(metadata_path))
        original_metadata = json.loads(untouched[metadata_path])
        assert metadata["line_start"] == original_metadata["line_start"] + 2
        assert metadata["line_end"] == original_metadata["line_end"] + 2
        assert refreshed == {name: value for name, value in untouched.items()
                             if name != metadata_path}
        assert (
            _run(
                "check-code", "--extracted_projects", selection, cwd=tmp_path
            ).returncode
            == 0
        )

        _extract_cli(source, build, selection)

        assert _entry(build, source)["complete"] is True
        assert len(_entry(build, source)["records"]) == 2

    def test_legacy_multisource_adoption_records_actual_checks_without_claiming_full_parse(
        self, tmp_path, monkeypatch
    ):
        source, other, build = (
            tmp_path / "old.rst",
            tmp_path / "new.rst",
            tmp_path / BUILD_NAME,
        )
        source.write_text(_program("Old"))
        other.write_text(_program("New"))
        _extract_cli(source, build)
        legacy_store(inventory.Inventory(build), [source])
        selection = build / "legacy.json"
        ep.ProjectsList({"Old": True, "New": True}).to_json_file(str(selection))
        parsed = []
        original = blocks.Block.get_blocks_from_rst

        def parse(filename, text, **kwargs):
            parsed.append(filename)
            return original(filename, text, **kwargs)

        monkeypatch.setattr(blocks.Block, "get_blocks_from_rst", parse)
        monkeypatch.chdir(build)

        assert ep.analyze_file(str(other), str(selection)) is False
        assert parsed == [str(other)]

        current = ep.ProjectsList.from_json_file(str(selection))

        assert current is not None
        assert current.sources is not None
        assert current.sources[str(source)]["complete"] is False

        checked = _run("check-code", "--extracted_projects", selection, cwd=tmp_path)

        assert checked.returncode == 0, checked.stdout + checked.stderr

        stored = inventory.Inventory(build).sources

        assert set(stored) == {str(source), str(other)}
        assert stored[str(source)]["complete"] is False

        for name in (str(source), str(other)):
            assert all(
                record["check"]["status_ok"] is True
                for record in stored[name]["records"].values()
            )

    def test_unreadable_unselected_old_metadata_does_not_block_valid_partial_target(
        self, tmp_path
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        source.write_text(_program("Earlier") + _program("Later"))
        selection = build / SELECTION_NAME
        _extract_cli(source, build, selection)
        records = _records(build)
        unselected_path, _ = records[0]
        selected_path, selected_block = records[1]
        before = unselected_path.read_bytes()
        unselected_path.chmod(0)
        try:
            targeted = _run(
                "extract-code",
                "--build-dir",
                build,
                "--extracted_projects",
                selection,
                "--code-block-at",
                selected_block.line_start + 1,
                source,
                cwd=tmp_path,
            )

            assert targeted.returncode == 0, targeted.stdout + targeted.stderr

            current = _entry(build, source)

            assert current["complete"] is False
            assert (
                unselected_path.relative_to(build).as_posix() not in current["records"]
            )
            assert selected_path.relative_to(build).as_posix() in current["records"]

            checked = _run(
                "check-code", "--extracted_projects", selection, cwd=tmp_path
            )

            assert checked.returncode == 0, checked.stdout + checked.stderr
        finally:
            unselected_path.chmod(0o600)

        assert unselected_path.read_bytes() == before


# ---------------------------------------------------------------------------
# Reporting inventory and checking failures
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestInventoryFailureVisibility:
    @pytest.mark.parametrize("damage", ["unreadable", "digest_read", "changed"])
    def test_selected_metadata_failure_still_checks_later_valid_record(
        self, tmp_path, monkeypatch, capsys, damage
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        source.write_text(_program("Earlier") + _program("Later"))
        selection = build / SELECTION_NAME
        _extract_cli(source, build, selection)
        earlier, later = _records(build)
        before = selection.read_bytes()
        reached = []
        if damage == "unreadable":
            earlier[0].chmod(0)
        elif damage == "changed":
            earlier[0].write_bytes(earlier[0].read_bytes() + b"\n")
        else:
            read_bytes = Path.read_bytes

            def denied(path):
                if path == earlier[0]:
                    reached.append(path)
                    raise OSError("selected metadata digest unavailable")

                return read_bytes(path)

            monkeypatch.setattr(Path, "read_bytes", denied)

        caller = Path.cwd()
        try:
            assert check_projects.check_projects(str(build), str(selection)) is True
        finally:
            if damage == "unreadable":
                earlier[0].chmod(0o600)

        assert Path.cwd() == caller
        assert selection.read_bytes() == before

        output = capsys.readouterr().out

        assert "ERROR" in output
        assert str(earlier[0]) in output

        if damage == "digest_read":
            assert reached == [earlier[0]]

        assert not (earlier[0].parent / constants.BLOCK_CHECKS_FILENAME).exists()

        checked = BlockCheck.from_json_file(
            str(later[0].parent / constants.BLOCK_CHECKS_FILENAME)
        )

        assert checked is not None
        assert checked.status_ok is True
        assert "inventory example" in (later[0].parent / RUN_LOG_NAME).read_text()

    @pytest.mark.parametrize("failure", ["refresh", "write"])
    def test_selection_sync_failure_is_visible_after_actual_success(
        self, tmp_path, monkeypatch, capsys, failure
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        source.write_text(_program())
        selection = build / SELECTION_NAME
        _extract_cli(source, build, selection)
        before = selection.read_bytes()
        reached = []

        def denied(*args, **kwargs):
            reached.append(failure)
            raise OSError("selection {} denied".format(failure))

        monkeypatch.setattr(
            ep.ProjectsList,
            "refresh_inventory" if failure == "refresh" else "to_json_file",
            denied,
        )
        caller = Path.cwd()

        assert check_projects.check_projects(str(build), selection.name) is True
        assert Path.cwd() == caller
        assert reached == [failure]
        assert selection.read_bytes() == before
        assert "selection {} denied".format(failure) in capsys.readouterr().out

        path, _ = _records(build)[0]
        actual = BlockCheck.from_json_file(
            str(path.parent / constants.BLOCK_CHECKS_FILENAME)
        )

        assert actual is not None
        assert actual.status_ok is True
        assert (
            next(iter(_entry(build, source)["records"].values()))["check"]["timestamp"]
            == actual.timestamp
        )

    def test_relative_selection_sync_records_actual_failed_check(self, tmp_path):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        source.write_text(_program(result=1))
        selection = build / SELECTION_NAME
        _extract_cli(source, build, selection)
        caller = Path.cwd()

        assert check_projects.check_projects(str(build), selection.name) is True
        assert Path.cwd() == caller

        path, _ = _records(build)[0]
        actual = BlockCheck.from_json_file(
            str(path.parent / constants.BLOCK_CHECKS_FILENAME)
        )
        selected = ep.ProjectsList.from_json_file(str(selection))

        assert selected is not None
        assert selected.sources is not None

        recorded = next(iter(selected.sources[str(source)]["records"].values()))[
            "check"
        ]

        assert actual is not None
        assert recorded["status_ok"] is False
        assert recorded["timestamp"] == actual.timestamp
        assert recorded["fingerprint"] == actual.fingerprint

    def test_failure_to_invalidate_inventory_preserves_original_error_and_cwd(
        self, tmp_path, monkeypatch, capsys
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        source.write_text(_program())
        _extract_cli(source, build)
        before = inventory.Inventory(build).path.read_bytes()
        reached = []

        def parse(*args, **kwargs):
            reached.append("parse")
            raise ValueError("source parse failed")

        def invalidate(*args):
            reached.append("invalidate")
            raise OSError("invalidation publication denied")

        monkeypatch.setattr(blocks.Block, "get_blocks_from_rst", parse)
        monkeypatch.setattr(inventory.Inventory, "invalidate_source", invalidate)
        monkeypatch.chdir(build)
        with pytest.raises(ValueError, match="source parse failed"):
            ep.analyze_file(str(source))

        assert reached == ["parse", "invalidate"]
        assert Path.cwd() == build
        assert "Source inventory could not be invalidated" in capsys.readouterr().out
        assert inventory.Inventory(build).path.read_bytes() == before

    @pytest.mark.parametrize("with_skipped", [False, True])
    def test_invalid_core_state_is_visible_to_direct_discovery(
        self, tmp_path, capsys, with_skipped
    ):
        path = inventory.Inventory(tmp_path).path
        path.parent.mkdir()
        path.write_text("{")
        skipped = [] if with_skipped else None

        assert check_projects.get_projects(str(tmp_path), skipped=skipped) == {}
        assert "Could not load source inventory" in capsys.readouterr().out
        assert skipped == ([str(path)] if with_skipped else None)

    def test_unreadable_record_without_optional_skipped_list_still_reports_error(
        self, tmp_path, capsys
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        source.write_text(_program())
        _extract_cli(source, build)
        path, _ = _records(build)[0]
        path.chmod(0)
        try:
            assert check_projects.get_blocks([str(path)], literal=True) == {}
        finally:
            path.chmod(0o600)

        assert str(path) in capsys.readouterr().out

    @pytest.mark.parametrize("failure", ["read", "parse", "selection"])
    def test_source_level_failure_invalidates_prior_complete_baseline(
        self, tmp_path, monkeypatch, failure
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        source.write_text(_program())
        _extract_cli(source, build)

        assert _entry(build, source)["complete"] is True

        monkeypatch.chdir(build)
        selection = build / SELECTION_NAME
        with monkeypatch.context() as fault:
            if failure == "read":
                source.unlink()
                expected = OSError
            elif failure == "parse":

                def invalid(*args, **kwargs):
                    raise ValueError("cannot parse current source")

                fault.setattr(blocks.Block, "get_blocks_from_rst", invalid)
                expected = ValueError
            else:

                def denied(*args):
                    raise OSError("selection publication denied")

                fault.setattr(ep.ProjectsList, "to_json_file", denied)
                expected = OSError

            with pytest.raises(expected):
                ep.analyze_file(
                    str(source), str(selection) if failure == "selection" else None
                )

        assert Path.cwd() == build

        current = _entry(build, source)

        assert current["complete"] is False
        assert current["source_hash"] is None
        assert current["records"] == {}

    @pytest.mark.parametrize("shape", ["missing", "directory", "unreadable"])
    def test_supplied_unavailable_selection_fails_instead_of_scheduling_empty_success(
        self, tmp_path, shape
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        source.write_text(_program(result=1))
        _extract_cli(source, build)
        selection = build / "unavailable.json"
        if shape == "directory":
            selection.mkdir()
        elif shape == "unreadable":
            selection.write_text('{"projects":{}}')
            selection.chmod(0)

        try:
            failed = _run(
                "check-code",
                "--build-dir",
                build,
                "--extracted_projects",
                selection,
                cwd=tmp_path,
            )

            assert failed.returncode == 1, failed.stdout + failed.stderr
            assert str(selection) in failed.stdout
            assert "ERROR" in failed.stdout
            assert "Traceback" not in failed.stdout + failed.stderr
        finally:
            if shape == "unreadable":
                selection.chmod(0o600)

    def test_changed_enriched_metadata_fails_and_preserves_selection_snapshot(
        self, tmp_path
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        selection = build / SELECTION_NAME
        source.write_text(_program())
        _extract_cli(source, build, selection)
        path, _ = _records(build)[0]
        before = selection.read_bytes()
        path.write_text(path.read_text() + "\n")
        checked = _run("check-code", "--extracted_projects", selection, cwd=tmp_path)

        assert checked.returncode == 1
        assert "metadata does not match" in checked.stdout
        assert selection.read_bytes() == before
        assert not (path.parent / constants.BLOCK_CHECKS_FILENAME).exists()

    def test_unreadable_single_record_is_named_failure_with_cleanup(self, tmp_path):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        source.write_text(_program())
        _extract_cli(source, build)
        path, _ = _records(build)[0]
        path.chmod(0)
        caller = Path.cwd()
        try:
            assert check_code_block.check_code_block_json(str(path)) is True
            assert Path.cwd() == caller

            checked = _run("check-block", path, cwd=tmp_path)

            assert checked.returncode == 1
            assert "Traceback" not in checked.stdout + checked.stderr
        finally:
            path.chmod(0o600)

    @pytest.mark.parametrize("damage", ["json", "huge_time", "loop"])
    def test_invalid_persistent_state_is_a_named_failure_on_both_installed_commands(
        self, tmp_path, damage
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        source.write_text(_program())
        selection = build / SELECTION_NAME
        _extract_cli(source, build, selection)

        assert (
            _run(
                "check-code", "--extracted_projects", selection, cwd=tmp_path
            ).returncode
            == 0
        )

        store = inventory.Inventory(build)
        if damage == "loop":
            store.path.parent.rename(build / "saved-state")
            store.path.parent.symlink_to(".rst_pipeline")
        elif damage == "json":
            store.catalog_path.write_text("{")
        else:
            entry = copy.deepcopy(store.sources[str(source)])
            reference, record = next(iter(entry["records"].items()))
            record["check"]["timestamp"] = 10**400
            result = store.catalog.result(reference)

            assert result is not None

            result["timestamp"] = 10**400
            with sqlite3.connect(store.catalog_path) as connection:
                assert (
                    connection.execute(
                        "UPDATE sources SET payload=? WHERE source=?",
                        (json.dumps(entry), os.fsencode(str(source))),
                    ).rowcount
                    == 1
                )
                assert (
                    connection.execute(
                        "UPDATE records SET payload=? WHERE reference=?",
                        (json.dumps(record), os.fsencode(reference)),
                    ).rowcount
                    == 1
                )

            replace_result_payload(store.catalog, reference, result)

        selected_bytes = selection.read_bytes()
        for command, arguments in [
            ("extract-code", ("--build-dir", build, source)),
            ("check-code", ("--extracted_projects", selection)),
        ]:
            result = _run(command, *arguments, cwd=tmp_path)

            assert result.returncode == 1, result.stdout + result.stderr
            assert "ERROR" in result.stdout
            assert "Traceback" not in result.stdout + result.stderr
            assert selection.read_bytes() == selected_bytes

    def test_check_recording_error_continues_later_blocks_without_rewriting_selection(
        self, tmp_path, monkeypatch, capsys
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        source.write_text(_program("Earlier") + _program("Later"))
        selection = build / SELECTION_NAME
        _extract_cli(source, build, selection)
        before = selection.read_bytes()
        original = inventory.CheckSession.save
        calls = []

        def record(session, result, identity, reused=False):
            calls.append(session.path)
            if "Earlier" in session.path.parts:
                raise OSError("inventory summary denied")

            return original(session, result, identity, reused=reused)

        monkeypatch.setattr(inventory.CheckSession, "save", record)
        caller = Path.cwd()

        assert check_projects.check_projects(str(build), str(selection)) is True
        assert Path.cwd() == caller
        assert len(calls) == 2
        assert "inventory summary denied" in capsys.readouterr().out
        assert selection.read_bytes() == before

        later_path, _ = next((p, b) for p, b in _records(build) if b.project == "Later")

        assert "inventory example" in (later_path.parent / RUN_LOG_NAME).read_text()
        assert any(
            record["check"] and record["check"]["status_ok"]
            for record in _entry(build, source)["records"].values()
        )


# ---------------------------------------------------------------------------
# Recovering and cleaning up retained source records
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestRetainedOwnershipLifetime:
    @staticmethod
    def _checked_obsolete(tmp_path):
        source, other, build = (
            tmp_path / LESSON_NAME,
            tmp_path / "other.rst",
            tmp_path / BUILD_NAME,
        )
        selection = build / SELECTION_NAME
        source.write_text(_program("Obsolete", result=1))
        other.write_text(_program("Unrelated"))
        _extract_cli(source, build, selection)
        _extract_cli(other, build)
        checked = _run("check-code", "--build-dir", build, cwd=tmp_path)

        assert checked.returncode == 1
        assert "Running of example failed" in checked.stdout

        path, _ = _records(build, source)[0]
        actual = BlockCheck.from_json_file(
            str(path.parent / constants.BLOCK_CHECKS_FILENAME)
        )

        assert actual is not None
        assert actual.status_ok is False

        unrelated, _ = _records(build, other)[0]

        assert (
            next(iter(_entry(build, other)["records"].values()))["check"]["status_ok"]
            is True
        )

        return source, other, build, selection, path, unrelated

    @pytest.mark.parametrize("legacy", [False, True])
    @pytest.mark.parametrize("recovery", ["empty", "renamed"])
    def test_read_failure_then_full_recovery_removes_actual_obsolete_failure(
        self, tmp_path, legacy, recovery
    ):
        source, other, build, selection, obsolete, unrelated = self._checked_obsolete(
            tmp_path
        )
        unrelated_bytes = _bytes(unrelated.parent)
        unrelated_entry = copy.deepcopy(_entry(build, other))
        owned_files = list(_bytes(obsolete.parent))
        if legacy:
            block = blocks.CodeBlock.from_json_file(str(obsolete))

            assert block is not None

            replace_with_legacy_owner(obsolete, block)
            legacy_store(inventory.Inventory(build), [source])

        original_bytes = _bytes(obsolete.parent)
        for _ in range(2):
            source.chmod(0)
            try:
                failed = _run(
                    "extract-code",
                    "--build-dir",
                    build,
                    "--extracted_projects",
                    selection,
                    source,
                    cwd=tmp_path,
                )
            finally:
                source.chmod(0o600)

            assert failed.returncode == 1
            assert str(source) in failed.stdout
            assert "ERROR" in failed.stdout
            assert "Traceback" not in failed.stdout + failed.stderr

            current = _entry(build, source)

            assert current["source_hash"] is None
            assert current["complete"] is False
            assert current["records"] == {}
            assert current["projects"] == {}

            retained = current["retained_records"][
                obsolete.relative_to(build).as_posix()
            ]

            assert set(retained) == {"block"}
            fields = {
                "rst_file",
                "project",
                "line_start",
                "line_end",
                "accumulated_text_hash",
                "accumulated_text_hash_short",
            }
            if not legacy:
                fields.add("effective_sources")
                assert retained["block"]["effective_sources"] == {
                    SOURCE_NAME: hashlib.sha512((obsolete.parent / SOURCE_NAME).read_bytes()).hexdigest()
                }
            assert set(retained["block"]) == fields
            assert _bytes(obsolete.parent) == original_bytes

        source.write_text(
            "No code remains.\n" if recovery == "empty" else _program("Recovered")
        )
        _extract_cli(source, build, selection)

        assert not obsolete.parent.exists()
        assert all(not path.exists() for path in owned_files)

        current = _entry(build, source)

        assert current["complete"] is True
        assert "retained_records" not in current
        assert set(current["projects"]) == (
            set() if recovery == "empty" else {"Recovered"}
        )

        selected = json.loads(selection.read_text())

        assert "Obsolete" not in selected["projects"]
        assert "retained_records" not in selected["sources"][str(source)]

        checked = _run("check-code", "--build-dir", build, "--verbose", cwd=tmp_path)

        assert checked.returncode == 0
        assert "Checking project Obsolete" not in checked.stdout
        assert _bytes(unrelated.parent) == unrelated_bytes
        assert _entry(build, other) == unrelated_entry

    @pytest.mark.parametrize("recovery", ["empty", "renamed"])
    def test_partial_project_renames_remove_absent_outputs_and_preserve_failed_read_cleanup(
        self, tmp_path, recovery
    ):
        source, other, build, selection, obsolete, unrelated = self._checked_obsolete(
            tmp_path
        )
        original_bytes, unrelated_bytes = _bytes(obsolete.parent), _bytes(
            unrelated.parent
        )
        unrelated_entry = copy.deepcopy(_entry(build, other))
        prior_paths = {obsolete}
        for number, project in enumerate(("Selected", "Later")):
            prefix = "Changed prose {}.\n\n".format(number)
            source.write_text(prefix + _program(project))
            _extract_cli(
                source, build, selection, "--code-block-at", prefix.count("\n") + 2
            )
            current = _entry(build, source)

            assert current["complete"] is False
            assert set(current["projects"]) == {project}
            assert len(current["records"]) == 1
            assert all(not path.parent.exists() for path in prior_paths)
            assert "retained_records" not in current

            selected = json.loads(selection.read_text())

            assert set(selected["projects"]) == {project}
            public_records = copy.deepcopy(current["records"])
            for record in public_records.values():
                assert "source_index" not in record
                assert "occurrence_id" not in record["block"]
            assert selected["sources"][str(source)]["records"] == public_records
            assert all(
                "source_index" not in record for record in current["records"].values()
            )
            assert "retained_records" not in selected["sources"][str(source)]
            assert not obsolete.parent.exists()
            assert (
                _run(
                    "check-code", "--extracted_projects", selection, cwd=tmp_path
                ).returncode
                == 0
            )

            new_path = next(
                path
                for path, block in _records(build, source)
                if block.project == project
            )
            prior_paths.add(new_path)
            checked_bytes = _bytes(new_path.parent)
            checked_row = copy.deepcopy(_entry(build, source)["records"][new_path.relative_to(build).as_posix()])
            # Verified current examples retain their rows and actual results.
            _extract_cli(
                source, build, selection, "--code-block-at", prefix.count("\n") + 2
            )

            assert set(_entry(build, source)["projects"]) == {project}
            assert _entry(build, source)["records"][new_path.relative_to(build).as_posix()] == checked_row
            assert _bytes(new_path.parent) == checked_bytes

            if number == 0:
                source.chmod(0)
                try:
                    failed = _run(
                        "extract-code", "--build-dir", build, source, cwd=tmp_path
                    )
                finally:
                    source.chmod(0o600)

                assert failed.returncode == 1
                assert _entry(build, source)["records"] == {}
                assert set(_entry(build, source)["retained_records"]) == {
                    new_path.relative_to(build).as_posix()
                }
                assert _bytes(new_path.parent) == checked_bytes

        source.write_text(
            "No supported blocks.\n" if recovery == "empty" else _program("Recovered")
        )
        _extract_cli(source, build, selection)

        assert all(not path.parent.exists() for path in prior_paths)
        assert _entry(build, source)["complete"] is True
        assert "retained_records" not in _entry(build, source)
        assert _run("check-code", "--build-dir", build, cwd=tmp_path).returncode == 0
        assert _bytes(unrelated.parent) == unrelated_bytes
        assert _entry(build, other) == unrelated_entry

    @pytest.mark.parametrize("damage", ["missing", "unreadable", "malformed"])
    def test_unresolved_obsolete_metadata_reports_failure_until_owner_can_be_revalidated(
        self, tmp_path, damage
    ):
        source, other, build, selection, obsolete, unrelated = self._checked_obsolete(
            tmp_path
        )
        original = obsolete.read_bytes()
        unrelated_bytes = _bytes(unrelated.parent)
        unrelated_entry = copy.deepcopy(_entry(build, other))
        inventory.Inventory(build).invalidate_source(str(source))
        source.write_text("No current blocks.\n")
        if damage == "missing":
            obsolete.unlink()
        elif damage == "unreadable":
            obsolete.chmod(0)
        else:
            obsolete.write_text("{")

        try:
            for _ in range(2):
                failed = _run(
                    "extract-code",
                    "--build-dir",
                    build,
                    "--extracted_projects",
                    selection,
                    source,
                    cwd=tmp_path,
                )

                assert failed.returncode == 1
                assert "ERROR" in failed.stdout
                assert str(obsolete) in failed.stdout
                assert "Traceback" not in failed.stdout + failed.stderr
                assert obsolete.parent.is_dir()
                assert _entry(build, source)["records"] == {}
                assert _entry(build, source)["complete"] is False
                assert set(_entry(build, source)["retained_records"]) == {
                    obsolete.relative_to(build).as_posix()
                }
        finally:
            if damage == "unreadable":
                obsolete.chmod(0o600)

            obsolete.write_bytes(original)
        _extract_cli(source, build, selection)

        assert not obsolete.parent.exists()
        assert "retained_records" not in _entry(build, source)
        assert _run("check-code", "--build-dir", build, cwd=tmp_path).returncode == 0
        assert _bytes(unrelated.parent) == unrelated_bytes
        assert _entry(build, other) == unrelated_entry


# ---------------------------------------------------------------------------
# Checking aliased selections through installed commands
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestInstalledAliasedSelections:
    @pytest.mark.parametrize(
        "shape", ["canonical", "records_only", "enriched_alias", "duplicates"]
    )
    def test_accepted_internal_alias_checks_one_canonical_target_and_preserves_selection_contract(
        self, tmp_path, shape
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        source.write_text(_program())
        selection = build / SELECTION_NAME
        _extract_cli(source, build, selection)
        path, _ = _records(build)[0]
        reference = path.relative_to(build).as_posix()
        alias_directory = path.parent.parent / "alias"
        alias_directory.symlink_to(path.parent, target_is_directory=True)
        alias = (alias_directory / path.name).relative_to(build).as_posix()
        selected = json.loads(selection.read_text())
        references = [reference] if shape == "canonical" else [alias]
        if shape == "duplicates":
            references = [reference, alias, alias]

        selected["records"][str(source)] = references
        if shape == "records_only":
            selected.pop("sources")
        else:
            entry = selected["sources"][str(source)]
            record = entry["records"][reference]
            entry["records"] = {name: copy.deepcopy(record) for name in references}
            entry["projects"] = inventory.project_fingerprints(entry["records"])

        selection.write_text(json.dumps(selected))
        original_selection = selection.read_bytes()
        checked = _run(
            "check-code", "--extracted_projects", selection, "--verbose", cwd=tmp_path
        )

        assert checked.returncode == 0
        assert "Traceback" not in checked.stdout + checked.stderr
        assert checked.stdout.count("Number of code blocks: 1") == 1

        actual = BlockCheck.from_json_file(
            str(path.parent / constants.BLOCK_CHECKS_FILENAME)
        )

        assert actual is not None
        assert actual.status_ok is True

        current = json.loads(selection.read_text())
        recorded = _entry(build, source)["records"][reference]["check"]

        assert recorded["timestamp"] == actual.timestamp
        assert recorded["fingerprint"] == actual.fingerprint
        assert recorded["status_ok"] is True

        if shape == "records_only":
            assert selection.read_bytes() == original_selection
            assert "sources" not in current
            assert current["records"] == {str(source): [alias]}
        else:
            assert current["records"] == {str(source): [reference]}
            assert set(current["sources"][str(source)]["records"]) == {reference}
            assert (
                current["sources"][str(source)]["records"][reference]["check"]
                == recorded
            )

        before, log_bytes = (
            selection.read_bytes(),
            (path.parent / RUN_LOG_NAME).read_bytes(),
        )
        warm = _run(
            "check-code", "--extracted_projects", selection, "--verbose", cwd=tmp_path
        )

        assert warm.returncode == 0
        assert warm.stdout.count(WARM_CHECK_MESSAGE) == 1
        assert selection.read_bytes() == before
        assert (path.parent / RUN_LOG_NAME).read_bytes() == log_bytes

    def test_conflicting_alias_evidence_fails_without_rewriting_the_selection(
        self, tmp_path
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        source.write_text(_program())
        selection = build / SELECTION_NAME
        _extract_cli(source, build, selection)
        path, _ = _records(build)[0]
        reference = path.relative_to(build).as_posix()
        alias_directory = path.parent.parent / "alias"
        alias_directory.symlink_to(path.parent, target_is_directory=True)
        alias = (alias_directory / path.name).relative_to(build).as_posix()
        selected = json.loads(selection.read_text())
        selected["records"][str(source)].append(alias)
        entry = selected["sources"][str(source)]
        entry["records"][alias] = copy.deepcopy(entry["records"][reference])
        entry["records"][alias]["metadata_hash"] = "0" * 128
        entry["projects"] = inventory.project_fingerprints(entry["records"])
        selection.write_text(json.dumps(selected))
        before = selection.read_bytes()
        checked = _run("check-code", "--extracted_projects", selection, cwd=tmp_path)

        assert checked.returncode == 1
        assert "conflicting enriched metadata" in checked.stdout
        assert "Traceback" not in checked.stdout + checked.stderr
        assert selection.read_bytes() == before
