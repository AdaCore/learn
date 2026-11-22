"""Source occurrence identity, independent snapshots, and selected owners."""

import copy
import json
import os
from pathlib import Path
import shutil

import pytest

from rst_code_example_pipeline import blocks, check_code_block, check_projects
from rst_code_example_pipeline import constants, extract_projects, identities
from rst_code_example_pipeline.checks import BlockCheck

from .identity_helpers import (
    INTRODUCTION,
    LESSON_NAME,
    PROJECT_NAME,
    RUN_LOG_NAME,
    SELECTION_NAME,
    WARM_CHECK_MESSAGE,
    all_bytes as _all_bytes,
    block as _block,
    clients as _clients,
    context_source as _context_source,
    extract as _extract,
    legacy_prefix_export as _legacy_prefix_export,
    legacy_record as _legacy_record,
    relocated_legacy_record as _relocated_legacy_record,
    printed_program as _printed_program,
    records as _records,
    extract_command as _extract_command,
    check_command as _check_command,
    section as _section,
    simple_program as _simple_program,
    source_bytes as _source_bytes,
    write_record as _write_record,
)

BUILD_DIRECTORY = "build"
PROJECTS_DIRECTORY = "projects"
FIRST_SOURCE_NAME = "one.rst"
SECOND_SOURCE_NAME = "two.rst"
OTHER_SOURCE_NAME = "other.rst"
REPEATED_LEGACY_OUTPUT = "legacy repeated"
UNIQUE_LEGACY_OUTPUT = "legacy unique"
CONTEXT_HEADER_NAME = "values.h"
MAIN_SOURCE_NAME = "main.c"


# ---------------------------------------------------------------------------
# Identifying source occurrences
# ---------------------------------------------------------------------------

class TestSourceIdentity:
    def test_normalized_source_paths_and_identity_ignore_prose_and_text(self, tmp_path):
        source = tmp_path / LESSON_NAME
        block = _block(source)
        original = identities.occurrence_id(block, 3)
        moved = copy.deepcopy(block)
        moved.rst_file = str(tmp_path / "subdir" / ".." / LESSON_NAME)
        moved.line_start += 20
        moved.line_end += 20
        moved.text = "different body"
        moved.active = False

        assert identities.source_path(moved.rst_file) == str(source)
        assert identities.occurrence_id(moved, 3) == original
        assert len(original) == 64 and int(original, 16) >= 0

    @pytest.mark.parametrize("change", ["filename", "project", "ordinal"])
    def test_distinct_occurrences_have_distinct_identity(self, tmp_path, change):
        block = _block(tmp_path / "one" / LESSON_NAME)
        original = identities.occurrence_id(block, 0)
        if change == "filename":
            block.rst_file = str(tmp_path / "two" / LESSON_NAME)
        elif change == "project":
            block.project = "Other"

        assert (
            identities.occurrence_id(block, 1 if change == "ordinal" else 0) != original
        )

    def test_snapshot_hashes_exact_bytes_and_deduplicates_names(self, tmp_path):
        (tmp_path / "a.h").write_bytes(b"first\r\n")
        (tmp_path / "b.c").write_bytes(b"second\x00")
        snapshot = identities.source_snapshot(tmp_path, ["b.c", "a.h", "a.h"])

        assert list(snapshot) == ["a.h", "b.c"]
        assert snapshot == {
            "a.h": "cdbe2f91977a7ed7200542a41072651f70af2673cea4e9a9f68692284c073ed7",
            "b.c": "fad937724c3c8ed9d7a00459eadd08aac794fd43e473b921af3271b459a7a8d1",
        }

        (tmp_path / "a.h").write_bytes(b"first\n")

        assert identities.source_snapshot(tmp_path, snapshot) != snapshot

        with pytest.raises(OSError):
            identities.source_snapshot(tmp_path, ["missing.h"])

    def test_metadata_round_trip_and_legacy_defaults_preserve_public_hashes(
        self, tmp_path
    ):
        block = _block(tmp_path / LESSON_NAME)
        original = (block.text_hash, block.text_hash_short)

        assert block.occurrence_id is None and block.effective_sources is None

        block.occurrence_id = "source occurrence"
        block.effective_sources = {MAIN_SOURCE_NAME: "byte digest"}
        path = _write_record(tmp_path / "record", block)
        restored = blocks.CodeBlock.from_json_file(str(path))

        assert restored is not None
        assert restored.occurrence_id == block.occurrence_id
        assert restored.effective_sources == block.effective_sources
        assert (restored.text_hash, restored.text_hash_short) == original

    def test_legacy_fixture_defaults_preserve_recorded_public_hashes(self, tmp_path):
        data = _legacy_record(tmp_path / LESSON_NAME)
        path = tmp_path / constants.BLOCK_INFO_FILENAME
        path.write_text(json.dumps(data))

        restored = blocks.CodeBlock.from_json_file(str(path))

        assert restored is not None
        assert restored.occurrence_id is None
        assert restored.effective_sources is None
        assert restored.text_hash == data["text_hash"]
        assert restored.text_hash_short == data["text_hash_short"]


# ---------------------------------------------------------------------------
# Looking up source occurrences
# ---------------------------------------------------------------------------

class TestOccurrenceLookup:
    @pytest.fixture
    def sample(self, tmp_path):
        source = tmp_path / "content" / LESSON_NAME
        block = _block(source)
        root = tmp_path / BUILD_DIRECTORY
        directory = root / PROJECTS_DIRECTORY / block.project / block.text_hash_short
        _write_record(directory, block)
        return root, source, block, directory

    def test_legacy_and_secondary_records_match_their_own_source_range(self, sample):
        root, source, block, directory = sample
        second = copy.deepcopy(block)
        second.line_start, second.line_end = 20, 25
        secondary = directory.with_name(directory.name + "-another-occurrence")
        _write_record(secondary, second)

        assert (
            identities.find_block_directory(
                root, PROJECT_NAME, str(source), 4, block.text_hash_short
            )
            == directory
        )
        assert (
            identities.find_block_directory(
                root, PROJECT_NAME, str(source), 24, block.text_hash_short
            )
            == secondary
        )
        assert (
            identities.find_block_directory(
                root, PROJECT_NAME, str(source), 25, block.text_hash_short
            )
            is None
        )

    @pytest.mark.parametrize(
        "mismatch", ["source", "basename", "project", "hash", "line"]
    )
    def test_wrong_identity_never_falls_back_to_legacy_record(self, sample, mismatch):
        root, source, block, _ = sample
        filename = source
        project, text_hash, line = PROJECT_NAME, block.text_hash_short, 5
        if mismatch == "source":
            filename = source.with_name(OTHER_SOURCE_NAME)
        elif mismatch == "basename":
            filename = source.parent.parent / "other" / source.name
        elif mismatch == "project":
            project = "Other"
        elif mismatch == "hash":
            text_hash = "other-hash"
        else:
            line = block.line_start - 1

        assert (
            identities.find_block_directory(
                root, project, str(filename), line, text_hash
            )
            is None
        )

    def test_ambiguous_records_are_rejected(self, sample):
        root, source, block, directory = sample
        _write_record(directory.with_name(directory.name + "-duplicate"), block)

        assert (
            identities.find_block_directory(
                root, PROJECT_NAME, str(source), 5, block.text_hash_short
            )
            is None
        )

    def test_relative_legacy_source_is_anchored_at_build_directory(
        self, sample, monkeypatch
    ):
        root, source, block, directory = sample
        block.rst_file = os.path.relpath(source, root)
        _write_record(directory, block)
        monkeypatch.chdir(source.parent.parent)

        assert (
            identities.find_block_directory(
                root,
                PROJECT_NAME,
                str(Path("content") / LESSON_NAME),
                5,
                block.text_hash_short,
            )
            == directory
        )

    @pytest.mark.parametrize(
        "damage",
        ["missing", "json", "unicode", "start", "end", "source", "project", "hash"],
    )
    def test_damaged_records_are_not_lookup_candidates(self, sample, damage):
        root, source, block, directory = sample
        path = directory / constants.BLOCK_INFO_FILENAME
        if damage == "missing":
            path.unlink()
        elif damage == "json":
            path.write_text("{")
        elif damage == "unicode":
            path.write_bytes(b"\xff")
        else:
            data = json.loads(path.read_text())
            field = {
                "start": "line_start",
                "end": "line_end",
                "source": "rst_file",
                "project": "project",
                "hash": "text_hash_short",
            }[damage]
            data[field] = "wrong identity" if damage in ("project", "hash") else None
            path.write_text(json.dumps(data))

        assert (
            identities.find_block_directory(
                root, PROJECT_NAME, str(source), 5, block.text_hash_short
            )
            is None
        )

    def test_custom_root_dotted_project_and_irrelevant_entries(self, tmp_path):
        block = _block(tmp_path / LESSON_NAME, project="One.Two")
        root = tmp_path / BUILD_DIRECTORY
        directory = root / "custom" / "One" / "Two" / block.text_hash_short
        _write_record(directory, block)
        (directory.parent / "unrelated").mkdir()
        (directory.parent / (block.text_hash_short + "-file")).write_text(
            "not a directory"
        )

        assert (
            identities.find_block_directory(
                root, "One.Two", block.rst_file, 5, block.text_hash_short, "custom"
            )
            == directory
        )

    @pytest.mark.parametrize(
        "where,error",
        [
            ("record", OSError("read denied")),
            ("record", ValueError("bad path")),
            ("root", OSError("stat denied")),
        ],
    )
    def test_inaccessible_lookup_returns_no_other_occurrence(
        self, sample, monkeypatch, where, error
    ):
        root, source, block, _ = sample

        def fail(*_args, **_kwargs):
            raise error

        if where == "record":
            monkeypatch.setattr(blocks.CodeBlock, "from_json_file", fail)
        else:
            monkeypatch.setattr(Path, "is_dir", fail)

        assert (
            identities.find_block_directory(
                root, PROJECT_NAME, str(source), 5, block.text_hash_short
            )
            is None
        )


# ---------------------------------------------------------------------------
# Accumulated source snapshots
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestAccumulatedOccurrences:
    @pytest.mark.parametrize("language", ["ada", "c"])
    def test_identical_clients_keep_distinct_contexts_and_real_outcomes(
        self, tmp_path, monkeypatch, language
    ):
        source = tmp_path / LESSON_NAME
        source.write_text(_context_source(language))
        build = tmp_path / BUILD_DIRECTORY
        records = _extract(source, build, monkeypatch)
        clients = _clients(build)

        assert len(records) == 4 and len(clients) == 2

        first, second = clients

        assert first[1].text == second[1].text
        assert first[1].text_hash_short == second[1].text_hash_short
        assert first[0].parent.name == first[1].text_hash_short
        assert first[0].parent != second[0].parent
        assert first[1].occurrence_id != second[1].occurrence_id
        assert first[1].effective_sources != second[1].effective_sources

        dependency = "values.ads" if language == "ada" else CONTEXT_HEADER_NAME

        assert b"1" in _source_bytes(*first)[dependency]
        assert b"2" in _source_bytes(*second)[dependency]

        for expected_error, (path, block) in zip((False, True), clients):
            assert (
                identities.find_block_directory(
                    build,
                    block.project,
                    str(source),
                    block.line_start + 1,
                    block.text_hash_short,
                )
                == path.parent
            )
            assert check_code_block.check_block(block, str(path)) is expected_error

            checked = BlockCheck.from_json_file(
                str(path.parent / constants.BLOCK_CHECKS_FILENAME)
            )

            assert checked is not None and checked.status_ok is (not expected_error)
            assert checked.checks["RUN"].status_ok is (not expected_error)

        assert source.read_text() == _context_source(language)

    def test_equal_context_repeats_keep_both_source_occurrences(
        self, tmp_path, monkeypatch
    ):
        source = tmp_path / LESSON_NAME
        source.write_text(_context_source(values=(1, 1)))
        build = tmp_path / BUILD_DIRECTORY

        _extract(source, build, monkeypatch)
        clients = _clients(build)

        assert len(clients) == 2
        assert clients[0][1].effective_sources == clients[1][1].effective_sources
        assert clients[0][1].line_start != clients[1][1].line_start
        assert clients[0][1].occurrence_id != clients[1][1].occurrence_id
        assert clients[0][0].parent != clients[1][0].parent

    @pytest.fixture
    def checked_context(self, tmp_path, monkeypatch, language):
        source = tmp_path / LESSON_NAME
        source.write_text(_context_source(language, values=(1,)))
        build = tmp_path / "retained"

        _extract(source, build, monkeypatch)
        path, block = _clients(build)[0]

        assert check_code_block.check_block(block, str(path)) is False

        check_path = path.parent / constants.BLOCK_CHECKS_FILENAME
        return source, build, path, block, check_path, check_path.read_bytes()

    @pytest.mark.parametrize("language", ["ada", "c"])
    def test_prose_shift_preserves_the_warm_occurrence_check(
        self, monkeypatch, capsys, language, checked_context
    ):
        source, build, path, block, check_path, saved = checked_context
        source.write_text(INTRODUCTION + source.read_text())

        _extract(source, build, monkeypatch)
        moved_path, moved = _clients(build)[0]

        assert moved_path == path
        assert moved.occurrence_id == block.occurrence_id
        assert moved.line_start > block.line_start
        assert check_path.read_bytes() == saved

        capsys.readouterr()
        failed = check_code_block.check_block(moved, str(moved_path), verbose=True)

        assert failed is False
        assert WARM_CHECK_MESSAGE in capsys.readouterr().out
        assert check_path.read_bytes() == saved

    @pytest.mark.parametrize("language", ["ada", "c"])
    def test_dependency_change_invalidates_the_retained_check(
        self, tmp_path, monkeypatch, language, checked_context
    ):
        source, build, path, block, check_path, _ = checked_context
        source.write_text(_context_source(language, values=(2,)))

        _extract(source, build, monkeypatch)
        refreshed_path, refreshed = _clients(build)[0]

        assert refreshed_path == path
        assert not check_path.exists()
        assert refreshed.effective_sources != block.effective_sources
        assert check_code_block.check_block(refreshed, str(refreshed_path)) is True

        fresh = tmp_path / "fresh"

        _extract(source, fresh, monkeypatch)

        assert _source_bytes(*_clients(fresh)[0]) == _source_bytes(
            refreshed_path, refreshed
        )

    @pytest.mark.parametrize(
        "damage", ["missing", "bytes", "unexpected", "metadata", "symlink", "file"]
    )
    def test_damaged_snapshot_is_rebuilt_and_invalidates_check_evidence(
        self, tmp_path, monkeypatch, damage
    ):
        source = tmp_path / LESSON_NAME
        source.write_text(_context_source(values=(1,)))
        build = tmp_path / BUILD_DIRECTORY

        _extract(source, build, monkeypatch)
        path, block = _clients(build)[0]
        original = _source_bytes(path, block)
        (path.parent / RUN_LOG_NAME).write_text("stale output")
        outside = tmp_path / "external-evidence"
        if damage == "missing":
            (path.parent / CONTEXT_HEADER_NAME).unlink()
        elif damage == "bytes":
            (path.parent / CONTEXT_HEADER_NAME).write_text("wrong bytes")
        elif damage == "unexpected":
            (path.parent / "unowned.c").write_text("int Extra;")
        elif damage == "metadata":
            block.effective_sources = {MAIN_SOURCE_NAME: "wrong digest"}
            block.to_json_file(str(path))
        else:
            shutil.copytree(path.parent, outside)
            shutil.rmtree(path.parent)
            if damage == "symlink":
                path.parent.symlink_to(outside, target_is_directory=True)
            else:
                path.parent.write_text("not a source directory")

        _extract(source, build, monkeypatch)
        current = _clients(build)[0]

        assert _source_bytes(*current) == original
        assert not (path.parent / RUN_LOG_NAME).exists()
        assert not (path.parent / "unowned.c").exists()

        if damage in ("symlink", "file"):
            assert not path.parent.is_symlink()
            assert (outside / RUN_LOG_NAME).read_text() == "stale output"

    # -----------------------------------------------------------------------
    # Importing legacy occurrence records
    # -----------------------------------------------------------------------

    def test_legacy_occurrence_metadata_is_adopted_in_the_first_directory(
        self, tmp_path, monkeypatch
    ):
        source = tmp_path / LESSON_NAME
        source.write_text(_context_source(values=(1,)))
        build = tmp_path / BUILD_DIRECTORY

        _extract(source, build, monkeypatch)
        path, block = _clients(build)[0]
        legacy = _relocated_legacy_record(block)
        path.write_text(json.dumps(legacy))

        _extract(source, build, monkeypatch)
        (current,) = _clients(build)

        assert current[0] == path and path.parent.name == block.text_hash_short
        assert current[1].occurrence_id == block.occurrence_id
        assert current[1].effective_sources == block.effective_sources

    @pytest.mark.parametrize(
        "selected_index", [0, 1], ids=["earlier-repeat", "saved-later-repeat"]
    )
    def test_partial_migration_of_repeated_legacy_body_preserves_the_saved_occurrence(
        self, tmp_path, selected_index
    ):
        source = tmp_path / LESSON_NAME
        body = _printed_program(REPEATED_LEGACY_OUTPUT)
        section = _section(body)
        source.write_text(section + section)
        build = tmp_path / BUILD_DIRECTORY
        legacy_path, legacy, parsed = _legacy_prefix_export(source, build, 1)

        assert legacy.line_start == parsed[1].line_start
        assert legacy.line_end == parsed[1].line_end
        assert legacy_path.parent.name == legacy.text_hash_short
        assert REPEATED_LEGACY_OUTPUT in (legacy_path.parent / RUN_LOG_NAME).read_text()

        retained = _all_bytes(legacy_path.parent)
        manifest = build / SELECTION_NAME
        extracted = _extract_command(
            source,
            build,
            manifest=manifest,
            line=parsed[selected_index].line_start + 1,
            cwd=tmp_path,
        )

        assert extracted.returncode == 0, extracted.stdout + extracted.stderr

        if selected_index == 0:
            assert _all_bytes(legacy_path.parent) == retained
        occurrences = _clients(build)
        expected_ranges = {parsed[index].line_start for index in (selected_index, 1)}

        assert {block.line_start for _, block in occurrences} == expected_ranges
        assert len(occurrences) == len(expected_ranges)

        for index in (selected_index, 1):
            directory = identities.find_block_directory(
                build,
                PROJECT_NAME,
                str(source),
                parsed[index].line_start + 1,
                parsed[index].text_hash_short,
            )

            assert directory is not None

            if index == 1:
                assert directory == legacy_path.parent
        selected_path, selected = next(
            entry
            for entry in occurrences
            if entry[1].line_start == parsed[selected_index].line_start
        )

        assert selected.occurrence_id is not None

        selection = extract_projects.ProjectsList.from_json_file(str(manifest))

        assert selection is not None and selection.records == {
            str(source): [selected_path.relative_to(build).as_posix()]
        }

        checked = _check_command(manifest=manifest, cwd=tmp_path)

        assert checked.returncode == 0, checked.stdout + checked.stderr
        assert (
            REPEATED_LEGACY_OUTPUT in (selected_path.parent / RUN_LOG_NAME).read_text()
        )

        selected_check = selected_path.parent / constants.BLOCK_CHECKS_FILENAME

        assert selected_check.is_file()

        if selected_index == 0:
            assert _all_bytes(legacy_path.parent) == retained

    @pytest.mark.parametrize(
        "selected_index", [0, 1], ids=["earlier-repeat", "saved-later-repeat"]
    )
    def test_full_migration_after_a_partial_migration_preserves_both_warm_results(
        self, tmp_path, selected_index
    ):
        source = tmp_path / LESSON_NAME
        repeated = _section(_printed_program(REPEATED_LEGACY_OUTPUT))
        source.write_text(repeated + repeated)
        build = tmp_path / BUILD_DIRECTORY
        legacy_path, _, parsed = _legacy_prefix_export(source, build, 1)
        manifest = build / SELECTION_NAME

        partial = _extract_command(
            source,
            build,
            manifest=manifest,
            line=parsed[selected_index].line_start + 1,
            cwd=tmp_path,
        )

        assert partial.returncode == 0, partial.stdout + partial.stderr

        checked = _check_command(manifest=manifest, cwd=tmp_path)

        assert checked.returncode == 0, checked.stdout + checked.stderr

        (selected_path,) = (
            path
            for path, block in _clients(build)
            if block.line_start == parsed[selected_index].line_start
        )
        selected_check = selected_path.parent / constants.BLOCK_CHECKS_FILENAME
        modern_check = selected_check.read_bytes()

        full = _extract_command(source, build, manifest=manifest, cwd=tmp_path)

        assert full.returncode == 0, full.stdout + full.stderr

        complete = _clients(build)

        assert len(complete) == 2
        assert {block.line_start for _, block in complete} == {
            block.line_start for block in parsed
        }
        assert all(block.occurrence_id is not None for _, block in complete)
        assert selected_check.read_bytes() == modern_check
        assert (
            next(
                path
                for path, block in complete
                if block.line_start == parsed[1].line_start
            )
            == legacy_path
        )

        for path, block in complete:
            assert (
                identities.find_block_directory(
                    build,
                    PROJECT_NAME,
                    str(source),
                    block.line_start + 1,
                    block.text_hash_short,
                )
                == path.parent
            )
        full_check = _check_command(manifest=manifest, verbose=True, cwd=tmp_path)

        assert full_check.returncode == 0, full_check.stdout + full_check.stderr
        assert selected_check.read_bytes() == modern_check
        assert full_check.stdout.count(WARM_CHECK_MESSAGE) == 1

        evidence = {path: _all_bytes(path.parent) for path, _ in complete}
        rerun = _extract_command(source, build, manifest=manifest, cwd=tmp_path)

        assert rerun.returncode == 0, rerun.stdout + rerun.stderr

        warm = _check_command(manifest=manifest, verbose=True, cwd=tmp_path)

        assert warm.returncode == 0, warm.stdout + warm.stderr
        assert warm.stdout.count(WARM_CHECK_MESSAGE) == 2

        for path, before in evidence.items():
            assert _all_bytes(path.parent) == before

    def test_unique_legacy_occurrence_keeps_its_prefix_after_prose_shifts(
        self, tmp_path
    ):
        source = tmp_path / LESSON_NAME
        body = _printed_program(UNIQUE_LEGACY_OUTPUT)
        source.write_text(_section(body))
        build = tmp_path / BUILD_DIRECTORY
        legacy_path, legacy, _ = _legacy_prefix_export(source, build, 0)
        source.write_text(INTRODUCTION * 12 + source.read_text())
        manifest = build / SELECTION_NAME
        extracted = _extract_command(source, build, manifest=manifest, cwd=tmp_path)

        assert extracted.returncode == 0, extracted.stdout + extracted.stderr

        path, current = _clients(build)[0]

        assert len(_clients(build)) == 1 and path == legacy_path
        assert current.occurrence_id is not None
        assert current.line_start > legacy.line_end
        assert (
            identities.find_block_directory(
                build,
                PROJECT_NAME,
                str(source),
                current.line_start + 1,
                current.text_hash_short,
            )
            == path.parent
        )
        assert (
            identities.find_block_directory(
                build,
                PROJECT_NAME,
                str(source),
                legacy.line_start + 1,
                legacy.text_hash_short,
            )
            is None
        )

        checked = _check_command(manifest=manifest, cwd=tmp_path)

        assert checked.returncode == 0, checked.stdout + checked.stderr
        assert UNIQUE_LEGACY_OUTPUT in (path.parent / RUN_LOG_NAME).read_text()

        modern = _all_bytes(path.parent)
        repeated = _extract_command(source, build, manifest=manifest, cwd=tmp_path)

        assert repeated.returncode == 0, repeated.stdout + repeated.stderr

        warm = _check_command(manifest=manifest, verbose=True, cwd=tmp_path)

        assert warm.returncode == 0, warm.stdout + warm.stderr
        assert warm.stdout.count(WARM_CHECK_MESSAGE) == 1
        assert _all_bytes(path.parent) == modern

    def test_targeted_alias_project_does_not_adopt_another_projects_legacy_record(
        self, tmp_path
    ):
        source = tmp_path / LESSON_NAME
        body = _simple_program()
        source.write_text(
            _section(body, project="A.B", button="no_button", classes="c-nocheck")
            + _section(body, project="A/B", button="no_button", classes="c-nocheck")
        )
        parsed = [
            block
            for block in blocks.Block.get_blocks_from_rst(
                str(source), source.read_text()
            )
            if isinstance(block, blocks.CodeBlock)
        ]

        assert [block.project for block in parsed] == ["A.B", "A/B"]
        assert extract_projects.get_project_dir(
            "A.B"
        ) == extract_projects.get_project_dir("A/B")

        build, manifest = (
            tmp_path / BUILD_DIRECTORY,
            tmp_path / BUILD_DIRECTORY / SELECTION_NAME,
        )
        first = _extract_command(
            source,
            build,
            manifest=manifest,
            line=parsed[0].line_start + 1,
            cwd=tmp_path,
        )

        assert first.returncode == 0, first.stdout + first.stderr

        path, legacy = _records(build)[0]

        assert legacy.project == "A.B" and path.parent.name == legacy.text_hash_short

        legacy_data = _relocated_legacy_record(parsed[0], no_check=True)
        path.write_text(json.dumps(legacy_data))
        BlockCheck(
            legacy.text_hash, legacy.text_hash_short, status_ok=False
        ).to_json_file(str(path.parent / constants.BLOCK_CHECKS_FILENAME))
        (path.parent / RUN_LOG_NAME).write_text("retained legacy A.B evidence")
        before = _all_bytes(path.parent)
        selected = _extract_command(
            source,
            build,
            manifest=manifest,
            line=parsed[1].line_start + 1,
            cwd=tmp_path,
        )

        assert selected.returncode == 0, selected.stdout + selected.stderr
        assert _all_bytes(path.parent) == before

        records = {block.project: (record, block) for record, block in _records(build)}

        assert set(records) == {"A.B", "A/B"}
        assert records["A/B"][0].parent != path.parent

        for project, (record, block) in records.items():
            assert (
                identities.find_block_directory(
                    build,
                    project,
                    str(source),
                    block.line_start + 1,
                    block.text_hash_short,
                )
                == record.parent
            )
        selection = extract_projects.ProjectsList.from_json_file(str(manifest))

        assert selection is not None and selection.records == {
            str(source): [records["A/B"][0].relative_to(build).as_posix()]
        }

        checked = _check_command(manifest=manifest, cwd=tmp_path)

        assert checked.returncode == 0, checked.stdout + checked.stderr
        assert _all_bytes(path.parent) == before

    # -----------------------------------------------------------------------
    # Source ownership and cleanup
    # -----------------------------------------------------------------------

    def test_foreign_secondary_occurrence_is_rejected_without_overwriting_its_evidence(
        self, tmp_path, monkeypatch, capsys
    ):
        source = tmp_path / LESSON_NAME
        source.write_text(_context_source())
        build = tmp_path / BUILD_DIRECTORY

        _extract(source, build, monkeypatch)
        path, block = _clients(build)[1]
        wanted_occurrence = block.occurrence_id
        block.occurrence_id = "another-source-occurrence"
        block.to_json_file(str(path))
        (path.parent / RUN_LOG_NAME).write_text("foreign evidence")
        before = _all_bytes(path.parent)
        monkeypatch.chdir(build)

        failed = extract_projects.analyze_file(str(source))

        assert failed is True
        assert (
            "Occurrence directory belongs to another record" in capsys.readouterr().out
        )
        assert _all_bytes(path.parent) == before
        assert all(
            current.occurrence_id != wanted_occurrence for _, current in _records(build)
        )

    def test_full_cleanup_preserves_unreadable_records_and_unlinks_owned_symlinks_only(
        self, tmp_path, monkeypatch
    ):
        source = tmp_path / LESSON_NAME
        source.write_text(_context_source(values=(1,)))
        build = tmp_path / BUILD_DIRECTORY

        _extract(source, build, monkeypatch)
        path, block = _clients(build)[0]
        outside = tmp_path / "outside"
        _write_record(outside, block)
        (outside / "sentinel").write_text("keep external bytes")
        linked = path.parent.parent / "obsolete-owned-link"
        linked.symlink_to(outside, target_is_directory=True)
        damaged = path.parent.parent / "unreadable-old-record"
        damaged.mkdir()
        bad_record = damaged / constants.BLOCK_INFO_FILENAME
        bad_record.write_text("{")
        outside_before = _all_bytes(outside)
        monkeypatch.chdir(build)

        assert extract_projects.analyze_file(str(source)) is False
        assert not linked.is_symlink() and not linked.exists()
        assert _all_bytes(outside) == outside_before
        assert bad_record.read_text() == "{"
        assert path.is_file()

    def test_accumulation_resets_for_each_source_file(self, tmp_path, monkeypatch):
        first, second = tmp_path / "first.rst", tmp_path / "second.rst"
        first.write_text(
            _section(
                "!only-first.h\n#define FIRST 1",
                button="no_button",
                classes="c-nocheck",
            )
            + _context_source(values=(1,))
        )
        second.write_text(_context_source(values=(1,)))
        build = tmp_path / BUILD_DIRECTORY

        _extract(first, build, monkeypatch)

        _extract(second, build, monkeypatch)
        clients = {block.rst_file: (path, block) for path, block in _clients(build)}

        assert "only-first.h" in clients[str(first)][1].effective_sources
        assert "only-first.h" not in clients[str(second)][1].effective_sources
        assert not (clients[str(second)][0].parent / "only-first.h").exists()

    def test_removed_source_and_obsolete_owned_occurrence_do_not_survive_full_refresh(
        self, tmp_path, monkeypatch
    ):
        source = tmp_path / LESSON_NAME
        extra = _section(
            "!obsolete.h\n#define OLD 1", button="no_button", classes="c-nocheck"
        )
        source.write_text(extra + _context_source(values=(1,)))
        build = tmp_path / BUILD_DIRECTORY
        manifest = build / SELECTION_NAME

        _extract(source, build, monkeypatch, manifest=manifest)
        obsolete_path = _records(build)[0][0]

        assert "obsolete.h" in _clients(build)[0][1].effective_sources

        other = tmp_path / OTHER_SOURCE_NAME
        other.write_text(
            _section(
                "!other.h\n#define OTHER 1", button="no_button", classes="c-nocheck"
            )
        )

        _extract(other, build, monkeypatch, manifest=manifest)
        other_path = next(
            path for path, block in _records(build) if block.rst_file == str(other)
        )
        untouched = _all_bytes(other_path.parent)
        source.write_text(_context_source(values=(1,)))

        _extract(source, build, monkeypatch, manifest=manifest)

        assert not obsolete_path.exists()
        assert "obsolete.h" not in _clients(build)[0][1].effective_sources
        assert not (_clients(build)[0][0].parent / "obsolete.h").exists()
        assert _all_bytes(other_path.parent) == untouched

    def test_same_basename_sources_are_independent_in_both_orders(
        self, tmp_path, monkeypatch
    ):
        sources = []
        for name, value in (("one", 1), ("two", 2)):
            source = tmp_path / name / LESSON_NAME
            source.parent.mkdir()
            source.write_text(_context_source(values=(value,)))
            sources.append(source)
        snapshots = []
        for order, inputs in enumerate((sources, list(reversed(sources)))):
            build = tmp_path / str(order)
            manifest = build / SELECTION_NAME
            for source in inputs:
                _extract(source, build, monkeypatch, manifest=manifest)
            clients = _clients(build)

            assert len(clients) == 2
            assert clients[0][0].parent != clients[1][0].parent

            snapshots.append(
                {block.rst_file: _source_bytes(path, block) for path, block in clients}
            )
            selection = extract_projects.ProjectsList.from_json_file(str(manifest))

            assert selection is not None and selection.records is not None
            assert set(selection.records) == set(map(str, sources))

        assert snapshots[0] == snapshots[1]

    # -----------------------------------------------------------------------
    # Selecting and checking accumulated occurrences
    # -----------------------------------------------------------------------

    def test_fresh_targeted_and_full_extraction_have_same_context_identity_and_path(
        self, tmp_path, monkeypatch
    ):
        source = tmp_path / LESSON_NAME
        other = _section(
            "!values.h\n#define VALUE 99",
            project="Other",
            button="no_button",
            classes="c-nocheck",
        )
        source.write_text(
            other
            + _context_source(values=(0, 1))
            + _section(
                "!later.h\n#define LATER 1", button="no_button", classes="c-nocheck"
            )
        )
        full, partial = tmp_path / "full", tmp_path / "partial"

        _extract(source, full, monkeypatch)
        full_path, full_block = _clients(full)[1]

        _extract(source, partial, monkeypatch, selection=full_block.line_start + 1)
        (selected,) = _records(partial)
        selected_path, selected_block = selected

        assert selected_block.occurrence_id == full_block.occurrence_id
        assert selected_path.relative_to(partial) == full_path.relative_to(full)
        assert _source_bytes(*selected) == _source_bytes(full_path, full_block)
        assert selected_block.effective_sources == full_block.effective_sources
        assert "later.h" not in selected_block.effective_sources
        assert (
            selected_path.parent / selected_block.project_filename
        ).read_bytes() == (full_path.parent / full_block.project_filename).read_bytes()
        assert check_code_block.check_block(selected_block, str(selected_path)) is False

    def test_partial_selection_preserves_unselected_records_and_does_not_check_their_failure(
        self, tmp_path, monkeypatch
    ):
        source = tmp_path / LESSON_NAME
        source.write_text(_context_source(values=(0, 1)))
        build = tmp_path / BUILD_DIRECTORY
        manifest = build / SELECTION_NAME

        _extract(source, build, monkeypatch, manifest=manifest)
        first, selected = _clients(build)

        assert check_code_block.check_block(first[1], str(first[0])) is True
        assert check_code_block.check_block(selected[1], str(selected[0])) is False

        retained = {path: _all_bytes(path.parent) for path, _ in _records(build)}
        # The real extraction command starts a fresh invocation selection.
        extracted = _extract_command(
            source,
            build,
            manifest=manifest,
            line=selected[1].line_start + 1,
            cwd=tmp_path,
        )

        assert extracted.returncode == 0, extracted.stdout + extracted.stderr

        inventory = extract_projects.ProjectsList.from_json_file(str(manifest))

        assert inventory is not None and inventory.records == {
            str(source): [selected[0].relative_to(build).as_posix()]
        }

        checked = _check_command(manifest=manifest, verbose=True, cwd=tmp_path)

        assert checked.returncode == 0, checked.stdout + checked.stderr
        assert checked.stdout.count(WARM_CHECK_MESSAGE) == 1

        for path, before in retained.items():
            assert _all_bytes(path.parent) == before

        _extract(source, build, monkeypatch, selection=99999)
        for path, before in retained.items():
            assert _all_bytes(path.parent) == before

    def test_partial_context_refresh_preserves_other_occurrences_and_other_source_file(
        self, tmp_path, monkeypatch
    ):
        source, other = tmp_path / LESSON_NAME, tmp_path / OTHER_SOURCE_NAME
        source.write_text(_context_source(values=(0, 1)))
        other.write_text(
            _section(
                "!unrelated.h\n#define OTHER 1", button="no_button", classes="c-nocheck"
            )
        )
        build = tmp_path / BUILD_DIRECTORY

        _extract(source, build, monkeypatch)

        _extract(other, build, monkeypatch)
        selected_path, selected = [
            entry for entry in _clients(build) if entry[1].rst_file == str(source)
        ][1]
        retained = {
            path: _all_bytes(path.parent)
            for path, _ in _records(build)
            if path != selected_path
        }
        source.write_text(source.read_text().replace("VALUE 1", "VALUE 2"))

        _extract(source, build, monkeypatch, selection=selected.line_start + 1)
        current = blocks.CodeBlock.from_json_file(str(selected_path))

        assert current is not None and current.occurrence_id == selected.occurrence_id
        assert current.effective_sources != selected.effective_sources
        assert b"VALUE 2" in (selected_path.parent / CONTEXT_HEADER_NAME).read_bytes()

        for path, before in retained.items():
            assert _all_bytes(path.parent) == before

    @pytest.mark.parametrize("language", ["ada", "c"])
    def test_installed_commands_preserve_both_opposite_client_results(
        self, tmp_path, language
    ):
        source = tmp_path / LESSON_NAME
        source.write_text(_context_source(language))
        build, manifest = (
            tmp_path / BUILD_DIRECTORY,
            tmp_path / BUILD_DIRECTORY / SELECTION_NAME,
        )
        extracted = _extract_command(source, build, manifest=manifest, cwd=tmp_path)

        assert extracted.returncode == 0, extracted.stdout + extracted.stderr

        checked = _check_command(manifest=manifest, cwd=tmp_path)

        assert checked.returncode == 1, checked.stdout + checked.stderr

        clients = _clients(build)

        assert len(clients) == 2

        for success, (path, block) in zip((True, False), clients):
            result = BlockCheck.from_json_file(
                str(path.parent / constants.BLOCK_CHECKS_FILENAME)
            )

            assert result is not None and result.status_ok is success
            assert result.checks["RUN"].status_ok is success
        before = {
            path.parent
            / constants.BLOCK_CHECKS_FILENAME: (
                path.parent / constants.BLOCK_CHECKS_FILENAME
            ).read_bytes()
            for path, _ in clients
        }
        repeated = _extract_command(source, build, manifest=manifest, cwd=tmp_path)

        assert repeated.returncode == 0, repeated.stdout + repeated.stderr

        warm = _check_command(manifest=manifest, verbose=True, cwd=tmp_path)

        assert warm.returncode == 1, warm.stdout + warm.stderr
        assert warm.stdout.count(WARM_CHECK_MESSAGE) == 2

        for path, content in before.items():
            assert path.read_bytes() == content


# ---------------------------------------------------------------------------
# Selecting extracted records
# ---------------------------------------------------------------------------

class TestSelectedRecords:
    @pytest.fixture
    def retained_failure(self, tmp_path):
        source = tmp_path / LESSON_NAME
        source.write_text(_section(_printed_program("retained failure", status=1)))
        build = tmp_path / BUILD_DIRECTORY
        extracted = _extract_command(source, build, cwd=tmp_path)

        assert extracted.returncode == 0, extracted.stdout + extracted.stderr

        failed = _check_command(build=build, cwd=tmp_path)

        assert failed.returncode == 1, failed.stdout + failed.stderr

        record, block = _clients(build)[0]

        assert block.active and not block.no_check

        check_record = BlockCheck.from_json_file(
            str(record.parent / constants.BLOCK_CHECKS_FILENAME)
        )

        assert check_record is not None and check_record.status_ok is False
        assert check_record.checks["RUN"].status_ok is False
        assert "retained failure" in (record.parent / RUN_LOG_NAME).read_text()

        evidence = _all_bytes(record.parent)
        return build, record, evidence

    @pytest.mark.parametrize(
        "explicit_empty", [False, True], ids=["legacy-all", "empty"]
    )
    @pytest.mark.toolchain
    def test_selection_controls_reuse_of_a_retained_real_failure(
        self, tmp_path, retained_failure, explicit_empty
    ):
        build, record, evidence = retained_failure
        path = build / SELECTION_NAME
        data = {PROJECTS_DIRECTORY: {PROJECT_NAME: True}}

        if explicit_empty:
            data["records"] = {}

        path.write_text(json.dumps(data))

        discovered = check_projects.get_projects(str(build), str(path))
        checked = _check_command(manifest=path, verbose=True, cwd=tmp_path)

        if explicit_empty:
            assert discovered == {}
            assert checked.returncode == 0, checked.stdout + checked.stderr
            assert WARM_CHECK_MESSAGE not in checked.stdout
            assert "Previous check of example has failed" not in checked.stdout
        else:
            assert [found for _, found in discovered[PROJECT_NAME]] == [str(record)]
            assert checked.returncode == 1, checked.stdout + checked.stderr
            assert checked.stdout.count(WARM_CHECK_MESSAGE) == 1
            assert "Previous check of example has failed" in checked.stdout

        assert _all_bytes(record.parent) == evidence

    @pytest.mark.parametrize("records", [None, {}], ids=["legacy", "explicit-empty"])
    def test_selection_round_trip_preserves_missing_and_empty_records(
        self, tmp_path, records
    ):
        path = tmp_path / SELECTION_NAME
        selection = extract_projects.ProjectsList({PROJECT_NAME: True}, records=records)

        selection.to_json_file(str(path))
        restored = extract_projects.ProjectsList.from_json_file(str(path))

        expected = {PROJECTS_DIRECTORY: {PROJECT_NAME: True}}
        if records is not None:
            expected["records"] = {}

        assert json.loads(path.read_text()) == expected
        assert restored is not None
        assert restored.records == records

    @pytest.mark.parametrize(
        "records", [[], {"source": "path"}, {"source": [1]}, {1: []}]
    )
    def test_invalid_selection_shape_is_rejected(self, records):
        with pytest.raises(ValueError):
            extract_projects.ProjectsList(records=records)

    def test_literal_selection_deduplicates_and_preserves_other_sources(self, tmp_path):
        root = tmp_path / BUILD_DIRECTORY
        first = _block(tmp_path / FIRST_SOURCE_NAME, no_check=True)
        second = _block(tmp_path / SECOND_SOURCE_NAME, no_check=True)
        path = _write_record(
            root / PROJECTS_DIRECTORY / PROJECT_NAME / "[literal]", first
        )
        other = _write_record(
            root / PROJECTS_DIRECTORY / PROJECT_NAME / "unselected", second
        )
        manifest = root / SELECTION_NAME
        selection = extract_projects.ProjectsList({PROJECT_NAME: True}, records={})
        relative = path.relative_to(root).as_posix()
        selection.replace_records(first.rst_file, [relative, relative], str(root))
        selection.to_json_file(str(manifest))
        found = check_projects.get_projects(str(root), str(manifest))

        assert [record for _, record in found[PROJECT_NAME]] == [str(path)]
        assert other.exists()

    @pytest.mark.parametrize(
        "damage", ["missing", "malformed", "escape", "symlink", "owner"]
    )
    def test_invalid_selected_record_fails_batch_without_dropping_valid_work(
        self, tmp_path, monkeypatch, capsys, damage
    ):
        root = tmp_path / BUILD_DIRECTORY
        source = tmp_path / FIRST_SOURCE_NAME
        good = _write_record(root / "good", _block(source, no_check=True))
        bad = _write_record(root / "bad", _block(source, no_check=True))
        references = [
            good.relative_to(root).as_posix(),
            bad.relative_to(root).as_posix(),
        ]
        records = {str(source): references}
        if damage == "missing":
            bad.unlink()
        elif damage == "malformed":
            bad.write_text("{")
        elif damage in ("escape", "symlink"):
            outside = _write_record(tmp_path / "outside", _block(source, no_check=True))
            if damage == "escape":
                references[1] = str(outside)
            else:
                bad.unlink()
                bad.symlink_to(outside)
        else:
            _write_record(
                bad.parent, _block(tmp_path / OTHER_SOURCE_NAME, no_check=True)
            )
        manifest = root / SELECTION_NAME
        extract_projects.ProjectsList(records=records).to_json_file(str(manifest))
        checked = []

        def remember_checked_record(block, path):
            checked.append(path)
            return False

        monkeypatch.setattr(check_projects, "check_block", remember_checked_record)
        original = Path.cwd()

        assert check_projects.check_projects(str(root), str(manifest)) is True
        assert Path.cwd() == original
        assert checked == [str(good)]
        assert "ERROR" in capsys.readouterr().out

    def test_conflicting_claim_fails_without_discarding_first_valid_owner(
        self, tmp_path, monkeypatch, capsys
    ):
        root = tmp_path / BUILD_DIRECTORY
        source = tmp_path / "first.rst"
        other = tmp_path / "second.rst"
        record = _write_record(root / "shared", _block(source, no_check=True))
        reference = record.relative_to(root).as_posix()
        manifest = root / SELECTION_NAME
        extract_projects.ProjectsList(
            records={
                str(source): [reference],
                str(other): [reference],
            }
        ).to_json_file(str(manifest))
        checked = []

        def remember_owner(block, path):
            checked.append((block.rst_file, path))
            return False

        monkeypatch.setattr(check_projects, "check_block", remember_owner)
        original = Path.cwd()

        failed = check_projects.check_projects(str(root), str(manifest))

        assert failed is True
        assert checked == [(str(source), str(record))]
        assert Path.cwd() == original
        assert "ERROR" in capsys.readouterr().out

    @pytest.mark.parametrize("content", ["{", "[]", '{"records": []}'])
    def test_invalid_manifest_fails_and_restores_caller_cwd(
        self, tmp_path, content, capsys
    ):
        manifest = tmp_path / SELECTION_NAME
        manifest.write_text(content)
        original = Path.cwd()

        assert check_projects.check_projects(str(tmp_path), str(manifest)) is True
        assert Path.cwd() == original
        assert "ERROR" in capsys.readouterr().out

    def test_legacy_inventory_adoption_retains_other_source_records(
        self, tmp_path, monkeypatch
    ):
        monkeypatch.chdir(tmp_path)
        first = _write_record(
            tmp_path / PROJECTS_DIRECTORY / PROJECT_NAME / "first",
            _block(tmp_path / FIRST_SOURCE_NAME),
        )
        second = _write_record(
            tmp_path / PROJECTS_DIRECTORY / PROJECT_NAME / "second",
            _block(tmp_path / SECOND_SOURCE_NAME),
        )
        selection = extract_projects.ProjectsList({PROJECT_NAME: True})
        selection.replace_records(str(tmp_path / FIRST_SOURCE_NAME), [], str(tmp_path))

        assert selection.records == {
            str(tmp_path / FIRST_SOURCE_NAME): [],
            str(tmp_path / SECOND_SOURCE_NAME): [
                second.relative_to(tmp_path).as_posix()
            ],
        }
        assert first.exists()

    def test_unreadable_legacy_record_is_not_silently_adopted(self, tmp_path):
        bad = (
            tmp_path
            / PROJECTS_DIRECTORY
            / PROJECT_NAME
            / "bad"
            / constants.BLOCK_INFO_FILENAME
        )
        bad.parent.mkdir(parents=True)
        bad.write_text("{")
        selection = extract_projects.ProjectsList({PROJECT_NAME: True})
        with pytest.raises(ValueError, match="Cannot adopt"):
            selection.replace_records(
                str(tmp_path / FIRST_SOURCE_NAME), [], str(tmp_path)
            )

    def test_legacy_overlapping_projects_adopt_each_record_only_once(
        self, tmp_path, monkeypatch
    ):
        monkeypatch.chdir(tmp_path)
        source = tmp_path / LESSON_NAME
        first = _write_record(
            tmp_path / PROJECTS_DIRECTORY / PROJECT_NAME / "first", _block(source)
        )
        child = _write_record(
            tmp_path / PROJECTS_DIRECTORY / PROJECT_NAME / "Child" / "second",
            _block(source, project="Example.Child"),
        )
        selection = extract_projects.ProjectsList(
            {PROJECT_NAME: True, "Example.Child": True}
        )
        selection.replace_records(str(tmp_path / OTHER_SOURCE_NAME), [], str(tmp_path))

        assert selection.records is not None
        assert sorted(selection.records[str(source)]) == sorted(
            path.relative_to(tmp_path).as_posix() for path in (first, child)
        )

    def test_invalid_source_path_is_rejected_without_an_optional_error_collector(
        self, tmp_path, capsys
    ):
        path = _write_record(tmp_path / "record", _block("invalid\x00source.rst"))
        found = check_projects.get_blocks(
            [str(path)],
            literal=True,
            expected_sources={str(path): str(tmp_path / LESSON_NAME)},
        )

        assert found == {}
        assert "Record source does not match selection" in capsys.readouterr().out

    @pytest.mark.parametrize("damage", ["manifest", "source", "reference"])
    def test_discovery_reports_invalid_selection_when_no_error_collector_is_supplied(
        self, tmp_path, capsys, damage
    ):
        source = tmp_path / LESSON_NAME
        path = _write_record(tmp_path / "record", _block(source))
        manifest = tmp_path / SELECTION_NAME
        if damage == "manifest":
            manifest.write_text("{")
        else:
            reference = (
                "../outside/block_info.json"
                if damage == "reference"
                else path.relative_to(tmp_path).as_posix()
            )
            extract_projects.ProjectsList(
                records={str(tmp_path / OTHER_SOURCE_NAME): [reference]}
            ).to_json_file(str(manifest))

        assert check_projects.get_projects(str(tmp_path), str(manifest)) == {}
        assert "ERROR" in capsys.readouterr().out
