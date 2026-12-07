"""Reject failed source contributions while retaining independent usable work."""

import json
import os
from pathlib import Path
import shutil

import pytest

from rst_code_example_pipeline import constants, extract_projects as ep
from rst_code_example_pipeline import identities, toolchain_info
from rst_code_example_pipeline.resource import Resource

from . import extraction_helpers as inputs
from .identity_helpers import (
    LESSON_NAME,
    PROJECT_NAME,
    RUN_LOG_NAME,
    all_bytes,
    printed_program,
    records,
    relocated_legacy_record,
    run,
    section,
    simple_program,
)


@pytest.fixture
def lesson(tmp_path):
    return tmp_path / LESSON_NAME


@pytest.fixture
def failure(tmp_path):
    return inputs.InjectedFailure(tmp_path / "saved-publication")


def assert_handled_failure(output, diagnostic):
    assert diagnostic in output
    assert "continuing with next one" in output
    assert "Traceback" not in output
    assert "No active exception to reraise" not in output


def assert_rollback_outputs(source, build, manifest):
    """Expect the two valid owners and their original dependency contents."""
    published = records(build)

    assert len(published) == 2
    assert [block.no_check for _, block in published] == [True, False]
    assert [block.run_it for _, block in published] == [False, True]
    assert all(f"!{inputs.REJECTED_NAME}" not in block.text for _, block in published)

    client_path, client = published[-1]
    assert client.effective_sources is not None
    assert set(client.effective_sources) == {inputs.DEPENDENCY_NAME, inputs.CLIENT_NAME}
    inputs.assert_clean_context(client_path.parent)
    inputs.assert_clean_context(build / "projects" / PROJECT_NAME / inputs.LATEST_NAME)
    inputs.assert_no_temporary_sources(build)
    inputs.assert_selected_records(source, build, manifest, published)
    inputs.assert_only_successful_contributions_cached(build, published)

    return published


# ---------------------------------------------------------------------------
# Restoring source files after failed extraction
# ---------------------------------------------------------------------------

@pytest.mark.parametrize("dangling", [False, True], ids=["live-target", "dangling-target"])
def test_metadata_failure_unlinks_the_public_example(
    lesson, tmp_path, monkeypatch, capsys, failure, dangling
):
    lesson.write_text(section(simple_program()))
    build = inputs.build_directory(tmp_path, monkeypatch)
    target = tmp_path / "missing" if dangling else failure.redirected
    destinations = []

    def fail_metadata_write(block):
        destination = Path.cwd()
        destinations.append(destination)
        failure.saved_output.update(all_bytes(destination))
        destination.rename(failure.redirected)
        destination.symlink_to(target, target_is_directory=True)
        failure.reject()

    monkeypatch.setattr(ep.blocks.CodeBlock, "to_json_file", fail_metadata_write)
    assert ep.analyze_file(str(lesson)) is True

    destination, = destinations
    assert destination.parent == build / ep.get_project_dir(PROJECT_NAME)
    assert_handled_failure(capsys.readouterr().out, failure.diagnostic)
    assert not os.path.lexists(destination)
    assert failure.saved_output
    assert all_bytes(failure.redirected) == failure.saved_output


@pytest.mark.toolchain
class TestSourceTransactions:
    @pytest.mark.parametrize(
        "install_failure",
        [inputs.fail_before_project, inputs.fail_before_metadata],
        ids=["project-file", "block-record"],
    )
    def test_failed_first_publication_leaves_no_source_context(
        self, lesson, tmp_path, monkeypatch, failure, install_failure
    ):
        lesson.write_text(inputs.rollback_lesson(first_publication=True))
        build = inputs.build_directory(tmp_path, monkeypatch)
        install_failure(monkeypatch, failure)

        failed = ep.analyze_file(str(lesson))

        assert failed is True
        assert failure.calls == [failure.diagnostic]
        assert Path.cwd() == build
        assert len(records(build)) == 2
        assert not list(build.rglob(inputs.REJECTED_NAME))
        inputs.assert_no_temporary_sources(build)
        inputs.assert_client_runs(build, failed_at=inputs.parsed_blocks(lesson)[0].line_start)

    @pytest.mark.parametrize(
        "install_failure",
        [
            inputs.fail_expansion,
            inputs.return_no_sources,
            inputs.fail_source_write,
            inputs.fail_source_hash,
            inputs.fail_before_install,
            inputs.fail_after_install,
            inputs.fail_occurrence_snapshot,
            inputs.fail_after_project,
            inputs.fail_after_metadata,
        ],
        ids=[
            "split-sources",
            "empty-split",
            "source-write",
            "source-hash",
            "before-context-install",
            "after-context-install",
            "occurrence-snapshot",
            "project-publication",
            "metadata-publication",
        ],
    )
    def test_failed_block_restores_sources_and_checks_following_client(
        self, lesson, tmp_path, monkeypatch, capsys, failure, install_failure
    ):
        lesson.write_text(inputs.rollback_lesson())
        build = inputs.build_directory(tmp_path, monkeypatch)
        manifest = build / inputs.SELECTION_NAME
        install_failure(monkeypatch, failure)

        failed = ep.analyze_file(str(lesson), str(manifest))

        assert failed is True
        assert failure.calls == [failure.diagnostic]
        assert Path.cwd() == build
        assert_handled_failure(capsys.readouterr().out, failure.diagnostic)
        assert_rollback_outputs(lesson, build, manifest)
        inputs.assert_client_runs(build, manifest, failed_at=inputs.parsed_blocks(lesson)[1].line_start)

    def test_failed_publication_unlinks_owned_symlink_and_preserves_target(
        self, lesson, tmp_path, monkeypatch, failure
    ):
        lesson.write_text(inputs.rollback_lesson())
        build = inputs.build_directory(tmp_path, monkeypatch)
        manifest = build / inputs.SELECTION_NAME
        inputs.fail_redirected_project(monkeypatch, failure)

        failed = ep.analyze_file(str(lesson), str(manifest))

        assert failed is True
        assert failure.calls == [failure.diagnostic]
        assert Path.cwd() == build
        assert failure.saved_output
        assert all_bytes(failure.redirected) == failure.saved_output
        assert_rollback_outputs(lesson, build, manifest)
        inputs.assert_client_runs(build, manifest, failed_at=inputs.parsed_blocks(lesson)[1].line_start)

    @pytest.mark.parametrize("path_kind", ["parent", "absolute", "deep-parent"])
    def test_rejected_source_basename_cannot_escape_transaction(
        self, lesson, tmp_path, monkeypatch, path_kind
    ):
        escaped_name = "escaped.c"
        rejected_name = {
            "parent": "../" + escaped_name,
            "absolute": str(tmp_path / escaped_name),
            "deep-parent": "../../../../" + escaped_name,
        }[path_kind]
        lesson.write_text(section(simple_program(), button="no_button"))
        build = inputs.build_directory(tmp_path, monkeypatch)
        monkeypatch.setattr(
            ep,
            "manual_chop",
            lambda lines: [Resource(rejected_name, ["int value;"])],
        )

        failed = ep.analyze_file(str(lesson))

        assert failed is True
        assert Path.cwd() == build
        assert not records(build)
        assert not list(tmp_path.rglob(escaped_name))
        inputs.assert_no_temporary_sources(build)

    def test_rejected_absolute_name_preserves_existing_external_bytes(
        self, lesson, tmp_path, monkeypatch
    ):
        external = tmp_path / "external" / "kept.c"
        external.parent.mkdir()
        original_bytes = b"preserve this external source\n"
        external.write_bytes(original_bytes)
        lesson.write_text(section(simple_program(), button="no_button"))
        build = inputs.build_directory(tmp_path, monkeypatch)
        monkeypatch.setattr(
            ep,
            "manual_chop",
            lambda lines: [Resource(str(external), ["int replacement;"])],
        )

        failed = ep.analyze_file(str(lesson))

        assert failed is True
        assert Path.cwd() == build
        assert external.read_bytes() == original_bytes
        assert not records(build)
        inputs.assert_no_temporary_sources(build)


# ---------------------------------------------------------------------------
# Continuing extraction after a failed block
# ---------------------------------------------------------------------------

def malformed_section(kind, *, project=PROJECT_NAME):
    if kind == "empty":
        body = (inputs.FIXTURES / "unmarked.c").read_text()
        return section(body, project=project, button="no_button")

    if kind == "ada":
        body = (inputs.FIXTURES / "invalid.adb").read_text()
        return section(body, project=project, language="ada", button="no_button")

    button = "prove_button" if kind == "prove" else ""
    return section(inputs.rejected_source(), project=project, button=button)


@pytest.mark.toolchain
class TestErrorContinuation:
    @pytest.mark.parametrize("kind", ["empty", "prove", "button"])
    @pytest.mark.parametrize("position", [0, 1, 2], ids=["first", "middle", "last"])
    def test_errors_are_aggregated_in_every_position(
        self, lesson, tmp_path, monkeypatch, kind, position
    ):
        examples = [
            inputs.unchecked_section(
                inputs.source_file("first.h"),
                project=inputs.FIRST_PROJECT,
            ),
            inputs.unchecked_section(
                inputs.source_file("second.h"),
                project=inputs.SECOND_PROJECT,
            ),
        ]
        examples.insert(position, malformed_section(kind, project="Rejected"))
        lesson.write_text("".join(examples))
        build = inputs.build_directory(tmp_path, monkeypatch)

        failed = ep.analyze_file(str(lesson))

        assert failed is True
        assert Path.cwd() == build
        assert {block.project for _, block in records(build)} == {
            inputs.FIRST_PROJECT,
            inputs.SECOND_PROJECT,
        }

    @pytest.mark.parametrize("button", ["prove_button", ""])
    def test_invalid_predecessor_cannot_change_targeted_context(
        self, lesson, tmp_path, monkeypatch, button
    ):
        lesson.write_text(inputs.rollback_lesson(rejected_button=button))
        selected_line = inputs.parsed_blocks(lesson)[-1].line_start + 1
        full = inputs.build_directory(tmp_path, monkeypatch, "full")

        assert ep.analyze_file(str(lesson)) is True
        assert Path.cwd() == full
        targeted = inputs.build_directory(tmp_path, monkeypatch, "targeted")
        monkeypatch.setattr(ep, "code_block_at", selected_line)

        assert ep.analyze_file(str(lesson)) is True
        assert Path.cwd() == targeted
        full_client = [(path, block) for path, block in records(full) if block.run_it]
        assert len(full_client) == 1
        inputs.assert_clean_context(full_client[0][0].parent)
        inputs.assert_client_runs(full, failed_at=inputs.parsed_blocks(lesson)[1].line_start)
        assert records(targeted) == []

        # An unsuccessful complete-project preflight must also preserve a
        # previous successful contribution and its real checking evidence.
        preserved = all_bytes(full / "projects")
        monkeypatch.chdir(full)
        assert ep.analyze_file(str(lesson)) is True
        assert all_bytes(full / "projects") == preserved

    @pytest.mark.parametrize("classes", ["c-nocheck", constants.CLASS_ADA_SYNTAX_ONLY])
    @pytest.mark.parametrize("button", ["prove_button", ""])
    def test_skip_and_syntax_only_preserve_declaration_exemptions(
        self, lesson, tmp_path, monkeypatch, classes, button
    ):
        lesson.write_text(section(simple_program(), button=button, classes=classes))
        build = inputs.build_directory(tmp_path, monkeypatch)

        failed = ep.analyze_file(str(lesson))

        assert failed is False
        published = records(build)
        assert len(published) == 1
        assert published[0][1].no_check or published[0][1].syntax_only

    @pytest.mark.parametrize("failure", ["empty", "raise", "declaration"])
    @pytest.mark.parametrize("target_exists", [True, False], ids=["valid", "dangling"])
    def test_failure_preserves_cwd_and_existing_private_tool_aliases(
        self, lesson, tmp_path, monkeypatch, failure, target_exists
    ):
        tools = tmp_path / "tools"
        selected = inputs.private_aliases(tools, target_exists=target_exists)
        aliases = inputs.alias_snapshot(selected)
        toolchain_info.init_toolchain_info()
        monkeypatch.setattr(
            toolchain_info,
            "TOOLCHAIN_PATH",
            dict(
                root=str(tools), selected=str(selected), default=str(tools / "default")
            ),
        )
        selectors = " ".join(
            f"{family}={inputs.TEST_VERSION}" for family in inputs.TOOL_FAMILIES
        )
        declared_button = "" if failure == "declaration" else "no_button"
        lesson.write_text(
            section(simple_program(), button=f"{declared_button} {selectors}")
        )
        observed = []

        def chop(lines):
            observed.append(failure)
            assert inputs.alias_snapshot(selected) == aliases

            if failure == "raise":
                raise OSError("selected expansion failed")

            return []

        monkeypatch.setattr(ep, "manual_chop", chop)
        build = inputs.build_directory(tmp_path, monkeypatch)

        failed = ep.analyze_file(str(lesson))

        assert failed is True
        assert Path.cwd() == build
        assert observed == ([] if failure == "declaration" else [failure])
        assert inputs.alias_snapshot(selected) == aliases
        assert not records(build)


# ---------------------------------------------------------------------------
# Reporting unreadable and invalid inputs
# ---------------------------------------------------------------------------

class TestInputErrors:
    def test_missing_input_restores_caller_directory(self, tmp_path, monkeypatch):
        monkeypatch.chdir(tmp_path)

        with pytest.raises(OSError):
            ep.analyze_file(str(tmp_path / "missing.rst"))

        assert Path.cwd() == tmp_path

    def test_invalid_selection_restores_caller_directory(
        self, lesson, tmp_path, monkeypatch
    ):
        lesson.write_text(inputs.unchecked_section(inputs.previous_source()))
        selection = tmp_path / inputs.SELECTION_NAME
        selection.write_text("{")
        monkeypatch.chdir(tmp_path)

        with pytest.raises(ValueError):
            ep.analyze_file(str(lesson), str(selection))

        assert Path.cwd() == tmp_path


# ---------------------------------------------------------------------------
# Removing only the current source's output
# ---------------------------------------------------------------------------

class TestOccurrenceRemovalOwnership:
    def test_same_identifier_does_not_make_another_source_an_owned_occurrence(
        self, lesson, tmp_path
    ):
        lesson.write_text(section(simple_program()))
        other = tmp_path / "other.rst"
        other.write_text(lesson.read_text())
        failed = inputs.parsed_blocks(lesson)[0]
        foreign = inputs.parsed_blocks(other)[0]
        assert failed.text_hash_short == foreign.text_hash_short
        failed.accumulated_text_hash_short = foreign.accumulated_text_hash_short = "a" * 32
        failed.accumulated_text_hash = foreign.accumulated_text_hash = "a" * 128
        project = tmp_path / "projects" / PROJECT_NAME
        owned_directory = project / "owned"
        foreign_directory = project / "foreign"

        for directory, block in (
            (owned_directory, failed),
            (foreign_directory, foreign),
        ):
            directory.mkdir(parents=True)
            block.to_json_file(str(directory / constants.BLOCK_INFO_FILENAME))

        retained = all_bytes(foreign_directory)

        from rst_code_example_pipeline.inventory import Inventory, digest
        store = Inventory(tmp_path)
        store.replace_source(
            str(lesson), digest(lesson.read_bytes()),
            [(owned_directory / constants.BLOCK_INFO_FILENAME).relative_to(tmp_path).as_posix()],
            complete=True,
        )
        store.remove_source(str(lesson))

        assert not owned_directory.exists()
        assert all_bytes(foreign_directory) == retained


# ---------------------------------------------------------------------------
# Rejecting failed occurrences from earlier runs
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestRetainedFailedOccurrences:
    def test_failed_owned_symlink_is_unlinked_without_removing_its_target(
        self, lesson, tmp_path, monkeypatch
    ):
        body = simple_program()
        lesson.write_text(section(body))
        build = inputs.build_directory(tmp_path, monkeypatch)
        assert ep.analyze_file(str(lesson)) is False
        path, _ = records(build)[0]
        exported = tmp_path / "saved-output"
        path.parent.rename(exported)
        path.parent.symlink_to(exported, target_is_directory=True)
        preserved = all_bytes(exported)
        lesson.write_text(section(body, button="prove_button"))

        failed = ep.analyze_file(str(lesson))

        assert failed is True
        assert not path.parent.is_symlink()
        assert all_bytes(exported) == preserved
        assert not records(build)

    @pytest.mark.parametrize("legacy", [False, True], ids=["current", "legacy"])
    @pytest.mark.parametrize(
        "changed_text", [False, True], ids=["same-text", "new-text"]
    )
    def test_partial_failure_preserves_all_prior_owned_and_foreign_output(
        self, lesson, tmp_path, monkeypatch, legacy, changed_text
    ):
        first = inputs.unchecked_section(inputs.source_file("retained.h"))
        original = simple_program()
        lesson.write_text(first + section(original))
        other = tmp_path / "other.rst"
        other.write_text(
            inputs.unchecked_section(
                inputs.source_file("other.h"), project=PROJECT_NAME
            )
        )
        input_block = inputs.parsed_blocks(lesson)[-1]
        build = inputs.build_directory(tmp_path, monkeypatch)
        manifest = build / inputs.SELECTION_NAME
        assert ep.analyze_file(str(lesson), str(manifest)) is False
        assert ep.analyze_file(str(other), str(manifest)) is False
        checked = run(
            "check-code",
            "--build-dir",
            build,
            "--extracted_projects",
            manifest,
            cwd=build,
        )
        assert checked.returncode == 0, checked.stdout + checked.stderr
        published = records(build)
        assert {block.project for _, block in published} == {PROJECT_NAME}

        failed_path, old_block = next(
            (path, block) for path, block in published if block.run_it
        )

        if legacy:
            failed_path.write_text(json.dumps(relocated_legacy_record(input_block)))

        retained = {path: all_bytes(path.parent) for path, block in published}
        replacement = (
            original.replace("return 0", "return 1") if changed_text else original
        )
        lesson.write_text(first + section(replacement, button="prove_button"))
        selected_line = inputs.parsed_blocks(lesson)[-1].line_start + 1
        monkeypatch.setattr(ep, "code_block_at", selected_line)

        failed = ep.analyze_file(str(lesson), str(manifest))

        assert failed is True
        assert Path.cwd() == build
        assert failed_path.parent.exists()
        assert len(records(build)) == len(published)
        assert all(not block.prove_it for _, block in records(build))

        for path, contents in retained.items():
            assert all_bytes(path.parent) == contents

        assert (
            identities.find_block_directory(
                build,
                old_block.project,
                str(lesson),
                old_block.line_start + 1,
                old_block.accumulated_text_hash_short,
            )
            == (None if legacy else failed_path.parent)
        )
        selection = ep.ProjectsList.from_json_file(str(manifest))
        assert selection is not None
        assert selection.records is not None
        assert selection.records[str(lesson)] == []
        assert len(selection.records[str(other)]) == 1

        after = run(
            "check-code",
            "--build-dir",
            build,
            "--extracted_projects",
            manifest,
            cwd=build,
        )
        assert after.returncode == 0, after.stdout + after.stderr


# ---------------------------------------------------------------------------
# Extraction failures through installed commands
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestExtractionCLI:
    @pytest.mark.parametrize(
        "kind, diagnostic",
        [
            ("empty", "Failed to chop example"),
            ("ada", "Could not chop files with gnatchop"),
            ("prove", "Wrong language selected for prove button"),
            ("button", "Expected at least 'no_button' indicator"),
        ],
    )
    def test_cli_reports_failure_and_checks_later_blocks(
        self, lesson, tmp_path, kind, diagnostic
    ):
        lesson.write_text(
            inputs.unchecked_section(inputs.previous_source())
            + malformed_section(kind)
            + section(inputs.client_source())
        )
        build = tmp_path / inputs.BUILD_NAME
        manifest = tmp_path / inputs.SELECTION_NAME

        result = run(
            "extract-code",
            "--build-dir",
            build,
            "--extracted_projects",
            manifest,
            lesson,
            cwd=tmp_path,
        )

        output = result.stdout + result.stderr
        assert result.returncode == 1, output
        assert diagnostic in output
        assert "TEST ERROR" in output
        assert "Traceback" not in output
        assert "No active exception to reraise" not in output
        assert_rollback_outputs(lesson, build, manifest)
        inputs.assert_client_runs(build, manifest, failed_at=inputs.parsed_blocks(lesson)[1].line_start)

    def test_accumulation_failure_keeps_later_independent_diagnostics(self, lesson, tmp_path):
        client = section(inputs.client_source())
        broken_client = section("!main.c\n#include \"unavailable.h\"\nint main(void) { return 0; }")
        lesson.write_text(
            inputs.unchecked_section(inputs.previous_source())
            + client
            + malformed_section("button")
            + client
            + malformed_section("prove")
            + broken_client
            + section(simple_program(), project="Other")
        )
        parsed = inputs.parsed_blocks(lesson)
        build = tmp_path / inputs.BUILD_NAME
        manifest = tmp_path / inputs.SELECTION_NAME
        extracted = run("extract-code", "--build-dir", build, "--extracted_projects",
                        manifest, lesson, cwd=tmp_path)
        output = extracted.stdout + extracted.stderr
        assert extracted.returncode == 1, output
        assert "Expected at least 'no_button' indicator" in output
        assert "Wrong language selected for prove button" in output
        assert f"at {lesson}:{parsed[4].line_start}" in output
        assert f"Source accumulation failed at {lesson}:{parsed[2].line_start}" in output

        published = records(build)
        assert [block.line_start for _, block in published] == [
            parsed[index].line_start for index in (0, 1, 3, 5, 6)]
        original, repeated, broken, independent = published[1:]
        assert original[1].accumulated_text_hash_short == repeated[1].accumulated_text_hash_short
        assert original[0].parent != repeated[0].parent
        assert repeated[0].parent.name.startswith("incomplete-")
        assert not identities.find_block_directory(build, PROJECT_NAME, str(lesson),
                                                   repeated[1].line_start, None)

        checked = run("check-code", "--build-dir", build, "--extracted_projects",
                      manifest, "--jobs", "2", cwd=tmp_path)
        output = checked.stdout + checked.stderr
        assert checked.returncode == 1, output
        assert f"Source accumulation failed at {lesson}:{parsed[2].line_start}" in output
        assert f"Source accumulation failed at {lesson}:{parsed[4].line_start}" in output
        assert "Expected at least 'no_button' indicator" in output
        assert "Wrong language selected for prove button" in output
        assert "unavailable.h" in output

        for path, block in (original, independent):
            assert block.accumulation_failures is None
            result = json.loads((path.parent / constants.BLOCK_CHECKS_FILENAME).read_text())
            assert result["status_ok"] is True
        first_failure = {
            "line": parsed[2].line_start,
            "text_hash": parsed[2].text_hash,
            "message": "Expected at least 'no_button' indicator, got none!",
        }
        second_failure = {
            "line": parsed[4].line_start,
            "text_hash": parsed[4].text_hash,
            "message": "Wrong language selected for prove button",
        }
        for (path, _), failures, phase, phase_ok in (
            (repeated, [first_failure], "RUN", True),
            (broken, [first_failure, second_failure], "BUILD", False),
        ):
            assert json.loads(path.read_text())["accumulation_failures"] == failures
            result = json.loads((path.parent / constants.BLOCK_CHECKS_FILENAME).read_text())
            assert result["status_ok"] is False
            assert result["checks"]["ACCUMULATION"]["status_ok"] is False
            assert result["checks"][phase]["status_ok"] is phase_ok

        rechecked = run("check-block", repeated[0], cwd=tmp_path)
        assert rechecked.returncode == 1, rechecked.stdout + rechecked.stderr
        assert "Source accumulation failed" in rechecked.stdout
        assert "Wrong language selected for prove button" not in rechecked.stdout

        standalone = tmp_path / "standalone"
        shutil.copytree(repeated[0].parent, standalone)
        metadata = standalone / constants.BLOCK_INFO_FILENAME
        data = json.loads(metadata.read_text())
        data["accumulation_failures"][0]["text_hash"] = None
        metadata.write_text(json.dumps(data))
        rechecked = run("check-block", metadata, cwd=tmp_path)
        assert rechecked.returncode == 1, rechecked.stdout + rechecked.stderr
        assert f"Source accumulation failed at {lesson}:{parsed[2].line_start}" in rechecked.stdout
        assert "Expected at least 'no_button' indicator" in rechecked.stdout

        lesson.write_text(inputs.unchecked_section(inputs.previous_source()) + client)
        fixed = run("extract-code", "--build-dir", build, lesson, cwd=tmp_path)
        assert fixed.returncode == 0, fixed.stdout + fixed.stderr
        assert not repeated[0].parent.exists()
        assert not broken[0].parent.exists()
        assert original[0].is_file()

    @pytest.mark.parametrize("missing_first", [True, False], ids=["before", "after"])
    def test_input_io_failure_retains_other_files(
        self, lesson, tmp_path, missing_first
    ):
        lesson.write_text(
            inputs.unchecked_section(inputs.previous_source())
            + section(inputs.client_source())
        )
        missing = tmp_path / "missing.rst"
        sources = [missing, lesson] if missing_first else [lesson, missing]
        build = tmp_path / inputs.BUILD_NAME

        result = run("extract-code", "--build-dir", build, *sources, cwd=tmp_path)

        assert result.returncode == 1, result.stdout + result.stderr
        assert str(missing) in result.stdout
        assert "TEST ERROR" in result.stdout
        assert "Traceback" not in result.stderr
        assert len(records(build)) == 2
        inputs.assert_client_runs(build)

    def test_selection_publication_error_reports_failure_without_traceback(
        self, lesson, tmp_path
    ):
        lesson.write_text(
            inputs.unchecked_section(inputs.previous_source())
            + section(inputs.client_source())
        )
        selection = tmp_path / inputs.SELECTION_NAME
        selection.mkdir()
        build = tmp_path / inputs.BUILD_NAME

        result = run(
            "extract-code",
            "--build-dir",
            build,
            "--extracted_projects",
            selection,
            lesson,
            cwd=tmp_path,
        )

        assert result.returncode == 1, result.stdout + result.stderr
        assert str(selection) in result.stdout
        assert "TEST ERROR" in result.stdout
        assert "Traceback" not in result.stderr
        assert len(records(build)) == 2
        assert selection.is_dir()
        inputs.assert_client_runs(build)

    def test_unwritable_selection_preserves_both_runnable_inputs(self, tmp_path):
        projects = ("Earlier", "Later")
        sources = []

        for project in projects:
            source = tmp_path / (project + ".rst")
            source.write_text(section(printed_program(project), project=project))
            sources.append(source)

        selection = tmp_path / inputs.SELECTION_NAME
        original = b"{ retained malformed selection\n"
        selection.write_bytes(original)
        selection.chmod(0o444)
        build = tmp_path / inputs.BUILD_NAME

        try:
            assert selection.is_file()
            assert os.access(selection, os.R_OK)
            assert not os.access(
                selection, os.W_OK
            ), "requires ordinary file permissions"

            extracted = run(
                "extract-code",
                "--build-dir",
                build,
                "--extracted_projects",
                selection,
                *sources,
                cwd=tmp_path,
            )

            output = extracted.stdout + extracted.stderr
            assert extracted.returncode == 1, output
            assert str(selection) in output
            assert "Permission denied" in output
            assert "TEST ERROR" in output
            assert "Traceback" not in output
            assert selection.read_bytes() == original
            published = records(build)
            assert len(published) == 2
            assert {block.project for _, block in published} == set(projects)

            checked = run("check-code", "--build-dir", build, cwd=tmp_path)

            assert checked.returncode == 0, checked.stdout + checked.stderr

            for path, block in published:
                assert block.run_it
                assert block.project in (path.parent / RUN_LOG_NAME).read_text()

            assert selection.read_bytes() == original
        finally:
            selection.chmod(0o644)
