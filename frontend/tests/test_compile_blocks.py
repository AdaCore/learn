"""The wrapper preserves incremental state and passes literal child arguments."""

import json
import os
from pathlib import Path
import shutil
import sys

import pytest

from rst_code_example_pipeline import constants, inventory

import wrapper_support as support


@pytest.fixture
def seeded_history(tmp_path):
    return support.seeded_history(tmp_path)


@pytest.fixture
def changed_history(seeded_history):
    return support.change_selected_source(seeded_history)


# ---------------------------------------------------------------------------
# Compilation wrapper arguments and option forwarding
# ---------------------------------------------------------------------------

class TestWrapperArguments:
    @pytest.mark.parametrize("option", ["--jobs", "-j"])
    def test_jobs_reaches_checker_and_preserves_literal_incremental_arguments(
        self, tmp_path, monkeypatch, option
    ):
        source = tmp_path / support.LITERAL_LESSON_NAME
        build = tmp_path / support.SPACED_BUILD_NAME
        arguments = [
            "--build-dir",
            build,
            option,
            "2",
            source,
            "--changed-files",
            source,
        ]

        status, calls = support.mock_wrapper(monkeypatch, arguments)

        assert status == 0
        assert len(calls) == 2
        extract, check = calls
        assert "--jobs" not in extract
        assert "-j" not in extract
        assert check[check.index("--jobs") + 1] == "2"
        assert extract[-3:] == [str(source), "--changed-files", str(source)]
        assert support.selection_argument(check) == support.selection_argument(extract)

    @pytest.mark.parametrize("jobs", ["0", "-1", "not-an-integer"])
    def test_invalid_jobs_preserves_baseline_before_any_child_is_started(
        self, tmp_path, monkeypatch, jobs
    ):
        build = tmp_path / support.BUILD_NAME
        build.mkdir()
        sentinel = build / "retained.txt"
        previous = b"existing source output\n"
        sentinel.write_bytes(previous)
        arguments = [
            "--build-dir",
            build,
            "--jobs",
            jobs,
            tmp_path / support.LESSON_NAME,
        ]

        status, calls = support.mock_wrapper(monkeypatch, arguments)

        assert status == 2
        assert calls == []
        assert sentinel.read_bytes() == previous

    @pytest.mark.parametrize("mode", ["changed", "since"])
    def test_literal_scope_and_existing_options_reach_their_children(
        self, tmp_path, monkeypatch, mode
    ):
        monkeypatch.chdir(tmp_path)
        source = tmp_path / support.LITERAL_LESSON_NAME
        source.write_text(support.program())
        build = tmp_path / support.SPACED_BUILD_NAME
        build.mkdir()
        sentinel = build / "retained.txt"
        sentinel.write_text("prior baseline")
        options = [
            "--build-dir",
            build,
            "--verbose",
            "--all-diagnostics",
            "--max-columns",
            "80",
            "--force-extraction",
            source,
        ]
        selectors = (
            ["--changed-files", source]
            if mode == "changed"
            else ["--since-commit", "HEAD"]
        )

        status, calls = support.mock_wrapper(monkeypatch, [*options, *selectors])

        assert status == 0
        assert len(calls) == 2
        assert sentinel.read_text() == "prior baseline"
        extract, check = calls
        assert extract[:3] == ["extract-code", "--build-dir", str(build)]
        assert extract[-3:] == [str(source), *map(str, selectors)]
        assert extract.count(str(source)) == (2 if mode == "changed" else 1)
        assert "--check-unchanged" in extract
        assert "--check-unchanged" not in check
        assert "--by-content" not in extract
        assert "--reuse-chapters" in check
        assert "--force-extraction" in extract
        assert "--force-extraction" not in check

        for command in calls:
            assert "--verbose" in command
            assert "--all-diagnostics" in command
            assert command[command.index("--max-columns") + 1] == "80"

        assert support.selection_argument(check) == support.selection_argument(extract)
        assert not (tmp_path / "marker").exists()

    def test_each_call_owns_and_removes_its_selection(self, tmp_path, monkeypatch):
        build = tmp_path / support.BUILD_NAME
        options = [
            "--build-dir",
            build,
            tmp_path / support.LESSON_NAME,
            "--since-commit",
            "HEAD",
        ]
        status, first_calls = support.mock_wrapper(monkeypatch, options)
        assert status == 0
        old = support.selection_argument(first_calls[0])
        assert not old.parent.exists()

        status, second_calls = support.mock_wrapper(monkeypatch, options)

        new = support.selection_argument(second_calls[0])
        assert status == 0
        assert old != new
        assert support.selection_argument(second_calls[1]) == new
        assert not new.parent.exists()
        assert second_calls[1][second_calls[1].index("--build-dir") + 1] == str(build)

    @pytest.mark.parametrize(
        "outcome, expected_children, missing_name",
        [
            pytest.param({"extraction": 1, "publish": False}, 1, None, id="preflight"),
            pytest.param({"extraction": 1}, 2, None, id="partial-extraction"),
            pytest.param(
                {"extraction": FileNotFoundError("extract-code unavailable")},
                1,
                "extract-code",
                id="missing-extractor",
            ),
            pytest.param(
                {"checking": FileNotFoundError("check-code unavailable")},
                2,
                "check-code",
                id="missing-checker",
            ),
            pytest.param({"checking": 1}, 2, None, id="failed-check"),
        ],
    )
    def test_failed_children_never_reuse_an_earlier_selection(
        self, tmp_path, monkeypatch, capsys, outcome, expected_children, missing_name
    ):
        build = tmp_path / support.BUILD_NAME
        build.mkdir()
        old = build / "extracted_projects_earlier.json"
        old_contents = "old failed selection must not be checked"
        old.write_text(old_contents)
        options = [
            "--build-dir",
            build,
            tmp_path / support.LESSON_NAME,
            "--since-commit",
            "HEAD",
        ]

        status, calls = support.mock_wrapper(monkeypatch, options, **outcome)

        assert status == 1
        assert old.read_text() == old_contents
        assert len(calls) == expected_children
        fresh = support.selection_argument(calls[0])
        assert fresh != old

        if expected_children == 2:
            assert calls[1][0] == "check-code"
            assert support.selection_argument(calls[1]) == fresh
        assert not fresh.parent.exists()

        if missing_name is not None:
            output = capsys.readouterr().out
            assert missing_name in output
            assert "unavailable" in output

    @pytest.mark.parametrize("keep", [False, True], ids=["clean-up", "retain"])
    def test_full_run_respects_explicit_retention(self, tmp_path, monkeypatch, keep):
        build = tmp_path / support.BUILD_NAME
        options = ["--build-dir", build, tmp_path / support.LESSON_NAME]

        if keep:
            options.insert(0, "--keep_files")

        status, calls = support.mock_wrapper(monkeypatch, options)

        assert status == 0
        assert len(calls) == 2
        assert build.exists() is keep
        extract, check = calls
        assert ("--by-content" in extract) is keep
        assert ("--check-unchanged" in extract) is keep
        assert ("--reuse-chapters" in check) is keep

    def test_selected_block_in_retained_build_uses_the_block_selection(self, tmp_path, monkeypatch):
        source = tmp_path / support.LESSON_NAME
        options = ["--keep_files", "--build-dir", tmp_path / support.BUILD_NAME,
                   "--code-block-at", "7", source]

        status, (extract, check) = support.mock_wrapper(monkeypatch, options)

        assert status == 0
        assert extract[extract.index("--code-block-at") + 1] == "7"
        assert "--by-content" not in extract
        assert "--check-unchanged" not in extract
        assert "--reuse-chapters" not in check


class TestInstalledRetainedWrapper:
    def test_missing_source_reports_failure_and_still_checks_present_source(self, tmp_path):
        missing = tmp_path / "missing.rst"
        present = tmp_path / support.LESSON_NAME
        build = tmp_path / support.BUILD_NAME
        present.write_text(support.program())

        options = ["--keep_files", "--build-dir", build, missing, present]
        result = support.run_wrapper(options, tmp_path)

        assert result.returncode == 1
        assert str(missing) in result.stdout
        support.assert_actual_check(
            support.only_record(build, present), succeeded=True, output=support.DEFAULT_OUTPUT
        )

    def test_edit_checks_new_program_and_reports_parser_warnings_in_input_order(self, tmp_path):
        first = tmp_path / "z.rst"
        second = tmp_path / "a.rst"
        first.write_text(support.program("First", output=support.ORIGINAL_OUTPUT))
        second.write_text(support.program("Second"))
        build = tmp_path / support.BUILD_NAME
        options = ["--keep_files", "--jobs", "2", "--build-dir", build, first, second]

        def warnings(result):
            assert result.returncode == 0, result.stdout + result.stderr
            return [line for line in result.stdout.splitlines()
                    if "doesn't have explanatory section!" in line]

        cold = warnings(support.run_wrapper(options, tmp_path))
        assert len(cold) == 2
        assert "project: First)" in cold[0]
        assert "project: Second)" in cold[1]
        retained = support.evidence(support.only_record(build, second).parent)
        first.write_text(support.program("First", output=support.CHANGED_OUTPUT))

        warm = warnings(support.run_wrapper(options, tmp_path))

        assert warm == cold
        support.assert_actual_check(
            support.only_record(build, first), succeeded=True, output=support.CHANGED_OUTPUT
        )
        support.assert_existing_evidence_unchanged(retained)


# ---------------------------------------------------------------------------
# Incremental extraction and checking through the wrapper
# ---------------------------------------------------------------------------

class TestInstalledIncrementalWrapper:
    def test_changed_scope_retains_baseline_and_ignores_unselected_failure(
        self, changed_history
    ):
        history = changed_history

        assert history.build.is_dir()
        assert not (history.repository / "marker").exists()
        retained = inventory.Inventory(history.build).sources[
            str(history.unrelated_source)
        ]
        assert retained == history.unrelated_entry
        support.assert_existing_evidence_unchanged(history.unrelated_evidence)
        assert {
            path: path.read_bytes() for path in history.historical_selections
        } == history.historical_selections

    @pytest.mark.parametrize("mode", ["changed", "since"])
    def test_noop_preserves_bytes_and_mtimes_and_leaves_no_selection(
        self, changed_history, tmp_path, mode
    ):
        history = changed_history
        support.commit(history.repository, "Update fixture body")
        before = support.evidence(history.build)

        # Observe the real handoff before the wrapper removes its private directory.
        checker = shutil.which("check-code")
        assert checker is not None
        commands = tmp_path / "commands"
        commands.mkdir()
        observed = tmp_path / "checked-selection.json"
        proxy = commands / "check-code"
        proxy.write_text(
            f"#!{sys.executable}\n"
            "import os, shutil, sys\n"
            "selection = sys.argv[sys.argv.index('--extracted_projects') + 1]\n"
            f"shutil.copyfile(selection, {str(observed)!r})\n"
            f"os.execv({checker!r}, [{checker!r}, *sys.argv[1:]])\n"
        )
        proxy.chmod(0o755)
        temporary = tmp_path / "temporary"
        temporary.mkdir()
        env = dict(os.environ, TMPDIR=str(temporary),
                   PATH=str(commands) + os.pathsep + os.environ["PATH"])
        options = ["--since-commit", "HEAD"]
        if mode == "changed":
            # A removed, uninventoried hint requires no extraction or write.
            hint = history.repository / "removed.rst"
            options = [hint, "--changed-files", hint]
        noop = support.run_wrapper(
            ["--build-dir", history.build, history.source, *options],
            history.repository,
            env,
        )

        assert noop.returncode == 0, noop.stdout + noop.stderr
        reference = support.only_record(history.build, history.source).relative_to(history.build)
        assert json.loads(observed.read_text())["records"] == {str(history.source): [reference.as_posix()]}
        assert not list(temporary.iterdir())
        assert history.build.is_dir()
        support.assert_existing_evidence_unchanged(before)
        selections = set(history.build.glob(support.SELECTION_PATTERN))
        assert selections == set(history.historical_selections)
        assert {
            path: path.read_bytes() for path in history.historical_selections
        } == history.historical_selections
        support.assert_existing_evidence_unchanged(history.unrelated_evidence)

    def test_invalid_revision_preserves_baseline_and_never_checks_old_selection(
        self, tmp_path
    ):
        source = tmp_path / support.LESSON_NAME
        build = tmp_path / support.BUILD_NAME
        support.initialize_repository(tmp_path)
        source.write_text(support.program(result=1))
        support.commit(tmp_path, "Record failing fixture source")
        seed = support.run_wrapper(
            ["--keep_files", "--build-dir", build, source], tmp_path
        )
        assert seed.returncode == 1
        historical = build / "extracted_projects_earlier.json"
        historical.write_text(json.dumps({"projects": {"Example": True}}))
        before = support.evidence(build)

        failed = support.run_wrapper(
            [
                "--build-dir",
                build,
                source,
                "--since-commit",
                "not-a-revision",
                "--verbose",
            ],
            tmp_path,
        )

        assert failed.returncode == 1
        assert "Git selection failed" in failed.stdout
        assert "Checking project" not in failed.stdout
        assert support.evidence(build) == before

    def test_partial_extraction_checks_fresh_valid_records_and_reports_failure(
        self, tmp_path
    ):
        source = tmp_path / support.LESSON_NAME
        build = tmp_path / support.BUILD_NAME
        invalid = (support.FIXTURES / "invalid-proof.rst").read_text()
        source.write_text(invalid + "\n" + support.program("Valid"))

        failed = support.run_wrapper(
            ["--build-dir", build, source, "--changed-files", source], tmp_path
        )

        assert failed.returncode == 1
        assert "Wrong language selected for prove button" in failed.stdout
        entry = inventory.Inventory(build).sources[str(source)]
        assert entry["complete"] is False
        assert set(entry["projects"]) == {"Valid"}
        support.assert_actual_check(
            support.only_record(build, source),
            succeeded=True,
            output=support.DEFAULT_OUTPUT,
        )

    @pytest.mark.parametrize("missing", ["extract-code", "check-code"])
    def test_missing_actual_child_executable_is_named(self, tmp_path, missing):
        source = tmp_path / support.LESSON_NAME
        build = tmp_path / support.BUILD_NAME
        binaries = tmp_path / "bin"
        source.write_text(support.program())
        binaries.mkdir()

        if missing == "check-code":
            installed = shutil.which("extract-code")
            assert installed is not None
            shutil.copy2(installed, binaries / "extract-code")

        environment = dict(os.environ, PATH=str(binaries))

        failed = support.run_wrapper(
            ["--build-dir", build, source, "--changed-files", source],
            tmp_path,
            environment,
        )

        assert failed.returncode == 1
        assert missing in failed.stdout
        assert "Traceback" not in failed.stdout + failed.stderr

        if missing == "extract-code":
            assert not list(build.rglob(constants.BLOCK_INFO_FILENAME))
        else:
            assert len(list(build.rglob(constants.BLOCK_INFO_FILENAME))) == 1
            assert not list(build.rglob(constants.BLOCK_CHECKS_FILENAME))
