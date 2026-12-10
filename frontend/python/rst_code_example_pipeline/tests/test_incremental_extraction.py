"""Incremental extraction retains trusted work and refreshes scoped changes."""

import copy
from contextlib import contextmanager
from pathlib import Path
import shutil

import pytest

from rst_code_example_pipeline import (
    blocks,
    check_projects,
    constants,
    incremental,
    inventory,
)
from rst_code_example_pipeline import extract_projects as ep, extraction_cache as ec

from . import incremental_helpers as inputs
from .environment_helpers import NEW, OLD, install_tool, tool_roots
from .identity_helpers import all_bytes, run


@pytest.fixture(autouse=True)
def disable_optional_git_locks(monkeypatch):
    monkeypatch.setenv("GIT_OPTIONAL_LOCKS", "0")


# ---------------------------------------------------------------------------
# Selecting sources for incremental extraction
# ---------------------------------------------------------------------------

class TestIncrementalSelection:
    @pytest.mark.parametrize(
        "options",
        [{}, {"changed_files": [], "since_commit": "HEAD"}, {"changed_files": []}],
    )
    def test_invalid_modes_preserve_existing_baseline(self, tmp_path, options):
        store, paths = inputs.baseline(tmp_path)
        before = inputs.evidence(store.root)

        with pytest.raises(ValueError):
            incremental.select(store.root, [str(paths[0][0])], **options)

        assert inputs.evidence(store.root) == before

    def test_scope_is_required_before_any_state_is_created(self, tmp_path):
        root = tmp_path / "not-created"

        with pytest.raises(ValueError, match="scope"):
            incremental.select(root, [], changed_files=["lesson.rst"])

        assert not root.exists()

    @pytest.mark.parametrize("name", ["removed.rst", "recorded.txt"])
    def test_explicit_missing_source_remains_selected_for_removal(self, tmp_path, name):
        store, _ = inputs.baseline(tmp_path, ("recorded.txt",))
        source = tmp_path / name
        source.unlink(missing_ok=True)
        before = inputs.evidence(store.root)

        selected = incremental.select(store.root, [str(source)], changed_files=[str(source)])

        assert selected.changed == []
        assert selected.removed == [str(source)]
        assert selected.reasons == {str(source): "source removed"}
        assert inputs.evidence(store.root) == before

    def test_recorded_source_replaced_by_directory_is_rejected(self, tmp_path):
        store, (saved, hint) = inputs.baseline(tmp_path, (inputs.SCOPED_FIRST, inputs.SCOPED_SECOND))
        source = saved[0]
        source.unlink()
        source.mkdir()
        before = inputs.evidence(store.root)

        with pytest.raises(ValueError, match="Incremental source is not a regular file") as error:
            incremental.select(store.root, [str(source.parent)], changed_files=[str(hint[0])])

        assert str(source) in str(error.value)
        assert inputs.evidence(store.root) == before

    @pytest.mark.parametrize(
        "shape", ["missing_directory", "fifo", "outside_hint", "non_rst_hint"]
    )
    def test_invalid_scope_or_hint_is_visible_and_nonmutating(self, tmp_path, shape):
        store, paths = inputs.baseline(tmp_path, (inputs.SCOPED_LESSON,))
        scope = tmp_path / inputs.SCOPE_NAME
        hint = paths[0][0]
        if shape == "missing_directory":
            scope = tmp_path / "missing-directory"
        elif shape == "fifo":
            import os

            scope = tmp_path / "source-pipe"
            os.mkfifo(scope)
        elif shape == "outside_hint":
            hint = tmp_path / "scope-sibling" / inputs.LESSON_NAME
        else:
            hint = scope / "notes.txt"
            hint.write_text("not an RST source")
        before = inputs.evidence(store.root)

        with pytest.raises(ValueError):
            incremental.select(store.root, [str(scope)], changed_files=[str(hint)])

        assert inputs.evidence(store.root) == before

    def test_changed_files_works_outside_git_and_checks_unhinted_scoped_sources(
        self, tmp_path
    ):
        store, paths = inputs.baseline(
            tmp_path, (inputs.SCOPED_FIRST, inputs.SCOPED_SECOND, "scope-sibling/c.rst")
        )
        first, second, unrelated = paths
        second[0].write_text("Changed source omitted from hints.\n")
        unrelated[0].write_text("Changed outside this scope.\n")

        selected = incremental.select(
            store.root,
            [str(tmp_path / inputs.SCOPE_NAME), str(first[0])],
            changed_files=[str(first[0])],
        )

        assert selected.changed == sorted([str(first[0]), str(second[0])])
        assert selected.removed == []
        assert selected.reasons[str(first[0])] == "selected change"
        assert "source bytes" in selected.reasons[str(second[0])]
        assert str(unrelated[0]) not in selected.reasons

    def test_force_refreshes_whole_scope_while_preserving_unrelated_entries(
        self, tmp_path
    ):
        store, paths = inputs.baseline(
            tmp_path, (inputs.SCOPED_FIRST, inputs.SCOPED_SECOND, "other/c.rst")
        )
        before = inputs.evidence(store.root)

        selected = incremental.select(
            store.root,
            [str(tmp_path / inputs.SCOPE_NAME)],
            changed_files=[str(paths[0][0])],
            force=True,
        )

        assert selected.changed == sorted(str(row[0]) for row in paths[:2])
        assert set(selected.reasons.values()) == {"forced extraction"}
        assert inputs.evidence(store.root) == before

    @pytest.mark.parametrize(
        "damage", inputs.BASELINE_DAMAGES, ids=lambda change: change.__name__
    )
    def test_unhinted_untrusted_source_is_refreshed(self, tmp_path, damage):
        store, paths = inputs.baseline(
            tmp_path, (inputs.SCOPED_FIRST, inputs.SCOPED_SECOND)
        )
        target = paths[1][0]
        damage(store, paths[1])

        selected = incremental.select(
            store.root,
            [str(tmp_path / inputs.SCOPE_NAME)],
            changed_files=[str(paths[0][0])],
        )

        assert selected.changed == sorted([str(paths[0][0]), str(target)])
        assert str(target) in selected.reasons
        assert selected.removed == []

    @pytest.mark.parametrize(
        "change", ["missing", "revision", "configuration", "runtime"]
    )
    def test_empty_source_needs_current_source_level_provenance(
        self, tmp_path, monkeypatch, change
    ):
        source, root = tmp_path / "empty.rst", tmp_path / inputs.BUILD_NAME
        source.write_text("No supported code.\n")
        store = inventory.Inventory(root)
        provenance = ec.source_provenance()
        saved = copy.deepcopy(provenance)
        if change != "missing":
            saved[
                {
                    "revision": "revision",
                    "configuration": "configuration",
                    "runtime": "python",
                }[change]
            ] = "old"
        store.replace_source(
            str(source),
            inventory.digest(source.read_bytes()),
            [],
            True,
            extraction=None if change == "missing" else saved,
        )
        ignored = tmp_path / inputs.HINT_NAME
        ignored.write_text("New input.\n")

        selected = incremental.select(
            root, [str(tmp_path)], changed_files=[str(ignored)]
        )

        assert str(source) in selected.changed
        assert "extractor or configuration" in selected.reasons[str(source)]

    def test_trusted_source_avoids_parser_and_chopping_and_preserves_bytes_and_mtimes(
        self, tmp_path, monkeypatch
    ):
        store, paths = inputs.baseline(tmp_path)
        inputs.repository(tmp_path)
        inputs.commit(tmp_path)
        before = inputs.evidence(store.root)

        for module, name in [
            (blocks.Block, "get_blocks_from_rst"),
            (ep, "manual_chop"),
            (ep, "real_gnatchop"),
            (ec, "_tool_identity"),
        ]:
            monkeypatch.setattr(
                module,
                name,
                lambda *args, **kwargs: pytest.fail("trusted manual source did work"),
            )
        monkeypatch.chdir(tmp_path)

        selected = incremental.select(
            store.root, [str(paths[0][0])], since_commit="HEAD"
        )

        assert selected.changed == selected.removed == []
        assert selected.reasons == {}
        assert inputs.evidence(store.root) == before

    @pytest.mark.parametrize("failure", ["stat", "read"])
    def test_unavailable_source_is_not_mistaken_for_deletion(
        self, tmp_path, monkeypatch, failure
    ):
        store, paths = inputs.baseline(
            tmp_path, (inputs.SCOPED_FIRST, inputs.SCOPED_SECOND)
        )
        source = paths[1][0]
        original = Path.stat if failure == "stat" else Path.read_bytes
        reached = []

        def denied(path, *args, **kwargs):
            if path == source:
                reached.append(path)
                raise PermissionError("source is unavailable")
            return original(path, *args, **kwargs)

        monkeypatch.setattr(Path, "stat" if failure == "stat" else "read_bytes", denied)

        selected = incremental.select(
            store.root,
            [str(tmp_path / inputs.SCOPE_NAME)],
            changed_files=[str(paths[0][0])],
        )

        assert reached
        assert str(source) in selected.changed
        assert str(source) not in selected.removed

    def test_directory_scope_does_not_follow_a_file_symlink_outside_scope(
        self, tmp_path
    ):
        store, paths = inputs.baseline(
            tmp_path, (inputs.SCOPED_LESSON, "outside/other.rst")
        )
        (tmp_path / inputs.SCOPE_NAME / "external.rst").symlink_to(paths[1][0])
        paths[1][0].write_text("Changed outside the explicit directory.\n")

        selected = incremental.select(
            store.root,
            [str(tmp_path / inputs.SCOPE_NAME)],
            changed_files=[str(paths[0][0])],
        )

        assert selected.changed == [str(paths[0][0])]
        assert str(paths[1][0]) not in selected.reasons

    def test_output_relocated_outside_the_build_requires_extraction(self, tmp_path):
        store, (hint, saved) = inputs.baseline(
            tmp_path, (inputs.SCOPED_FIRST, inputs.SCOPED_SECOND)
        )
        source, _, metadata, _ = saved
        outside = tmp_path / "relocated-example"
        metadata.parent.rename(outside)
        metadata.parent.symlink_to(outside, target_is_directory=True)
        before = inputs.evidence(outside)

        selected = incremental.select(
            store.root, [str(tmp_path / inputs.SCOPE_NAME)], changed_files=[str(hint[0])]
        )

        assert selected.changed == sorted([str(hint[0]), str(source)])
        assert selected.reasons[str(source)] == "output escapes build directory"
        assert inputs.evidence(outside) == before

    @pytest.mark.parametrize("change", ["unchanged", "path", "version", "selection", "unknown"])
    def test_relevant_chopping_identity_changes_refresh_and_restore_selected_tools(
        self, tmp_path, monkeypatch, change
    ):
        store, paths = inputs.baseline(tmp_path, (inputs.SCOPED_FIRST, inputs.SCOPED_SECOND))
        original = {"path": "/private/tool-one/gnatchop", "version": "fixture one"}
        selection = ["selected", "fixture-two" if change == "selection" else "fixture-one"]
        for source, reference, path, block in paths:
            block.language, block.manual_chop = "ada", False
            block.gnat_version = ["selected", "fixture-one"]
            block.extraction = {
                "key": inputs.RECORDED_EXTRACTION_KEY,
                "inputs": ec.inputs(block, tool_identity=original),
            }
            block.gnat_version = selection
            block.to_json_file(str(path))
            store.replace_source(
                str(source), inventory.digest(source.read_bytes()), [reference], True,
                extraction=ec.source_provenance(),
            )
        current = None if change == "unknown" else dict(original)
        if change in {"path", "version"}:
            assert current is not None
            current[change] = (
                "/private/tool-two/gnatchop" if change == "path" else "fixture two"
            )
        calls = []
        chosen_environment = {"PATH": "/private/selected-tool/bin"}
        active = []

        @contextmanager
        def environment(actual, commands=()):
            assert actual.gnat_version == selection
            assert commands == ("gnatchop",)
            calls.append("environment")
            active.append(chosen_environment)

            try:
                yield chosen_environment
            finally:
                active.pop()
                calls.append("restore")

        def probe(env=None):
            assert active == [chosen_environment]
            assert env is chosen_environment
            calls.append("probe")
            return current

        def reject_shared_alias_changes(*args):
            pytest.fail("incremental selection changed shared tool aliases")

        monkeypatch.setattr(incremental.toolchain_setup, "environment", environment)
        monkeypatch.setattr(
            incremental.toolchain_setup, "set_toolchain", reject_shared_alias_changes
        )
        monkeypatch.setattr(
            incremental.toolchain_setup, "reset_toolchain", reject_shared_alias_changes
        )
        monkeypatch.setattr(ec, "_tool_identity", probe)
        hint = tmp_path / inputs.HINT_NAME
        hint.write_text("New prose input.\n")
        before = Path.cwd()

        selected = incremental.select(
            store.root, [str(tmp_path)], changed_files=[str(hint)]
        )

        expected = [str(hint)]
        if change != "unchanged":
            expected.extend(str(source) for source, _, _, _ in paths)
        assert selected.changed == sorted(expected)
        assert {
            name: calls.count(name) for name in ("environment", "probe", "restore")
        } == {
            "environment": 1,
            "probe": 1,
            "restore": 1,
        }
        assert active == []
        assert Path.cwd() == before

    def test_chopping_tool_changes_only_refresh_sources_using_that_gnat_version(
        self, tmp_path, tool_roots
    ):
        _, tools = tool_roots
        store, paths = inputs.baseline(tmp_path, (inputs.SCOPED_FIRST, inputs.SCOPED_SECOND))
        for (source, reference, metadata, block), version in zip(paths, (OLD, NEW)):
            block.language, block.manual_chop = "ada", False
            block.gnat_version = ["selected", version]
            block.gprbuild_version = ["default", ""]
            block.gnatprove_version = ["default", ""]
            with incremental.toolchain_setup.environment(block, ("gnatchop",)) as env:
                block.extraction = {
                    "key": inputs.RECORDED_EXTRACTION_KEY,
                    "inputs": ec.inputs(block, env=env),
                }
            block.to_json_file(str(metadata))
            store.replace_source(
                str(source), inventory.digest(source.read_bytes()), [reference], True,
                extraction=ec.source_provenance(),
            )

        hint = tmp_path / inputs.HINT_NAME
        hint.write_text("New prose input.\n")
        selected = incremental.select(store.root, [str(tmp_path)], changed_files=[str(hint)])
        assert selected.changed == [str(hint)]

        install_tool(tools[("gnat", NEW, "gnatchop")], "updated chopping tool")
        selected = incremental.select(store.root, [str(tmp_path)], changed_files=[str(hint)])
        affected = str(paths[1][0])
        assert selected.changed == sorted([str(hint), affected])
        assert selected.reasons[affected] == "chopping inputs or tool changed"


# ---------------------------------------------------------------------------
# Selecting source changes from Git history
# ---------------------------------------------------------------------------

class TestGitIncrementalScope:
    def test_current_inventory_still_selects_changes_since_an_older_commit(
        self, tmp_path, monkeypatch
    ):
        repo = tmp_path / inputs.REPOSITORY_NAME
        inputs.repository(repo)
        store, paths = inputs.baseline(repo)
        first_commit = inputs.commit(repo)
        source, reference, _, _ = paths[0]
        source.write_text("Changed and committed source.\n")
        inputs.commit(repo)
        store.replace_source(
            str(source),
            inventory.digest(source.read_bytes()),
            [reference],
            True,
            extraction=ec.source_provenance(),
        )
        monkeypatch.chdir(repo)

        current = incremental.select(store.root, [str(source)], since_commit="HEAD")

        assert current.changed == current.removed == []
        assert current.reasons == {}

        selected = incremental.select(
            store.root, [str(source)], since_commit=first_commit
        )

        assert selected.changed == [str(source)]
        assert selected.removed == []
        assert selected.reasons[str(source)] == "selected change"

    @pytest.mark.parametrize(
        "name",
        [
            "spaces in name.rst",
            "Unicode-é.rst",
            "line\nbreak.rst",
            "tab\tname.rst",
            "literal;$(touch marker).rst",
            "-leading.rst",
        ],
    )
    def test_nul_delimited_paths_and_subdirectory_invocation_are_literal(
        self, tmp_path, monkeypatch, name
    ):
        repo = tmp_path / inputs.REPOSITORY_NAME
        inputs.repository(repo)
        store, paths = inputs.baseline(repo, ("scope/" + name,))
        inputs.commit(repo)
        source = paths[0][0]
        source.write_bytes(source.read_bytes() + b"changed")
        nested = repo / inputs.SCOPE_NAME / "nested"
        nested.mkdir()
        monkeypatch.chdir(nested)

        selected = incremental.select(store.root, [".."], since_commit="HEAD")

        assert selected.changed == [str(source)]
        assert selected.removed == []
        assert not (repo / "marker").exists()

    @pytest.mark.parametrize(
        "state", ["committed", "staged", "unstaged", "untracked", "deleted", "renamed"]
    )
    def test_git_states_include_actual_affected_sources(
        self, tmp_path, monkeypatch, state
    ):
        repo = tmp_path / inputs.REPOSITORY_NAME
        inputs.repository(repo)
        store, paths = inputs.baseline(repo, (inputs.SCOPED_LESSON,))
        revision = inputs.commit(repo)
        source = paths[0][0]
        new = source.with_name("new name.rst")
        if state == "deleted":
            source.unlink()
        elif state == "renamed":
            inputs.git(repo, "mv", str(source), str(new))
            new.write_text("Changed after staged rename.\n")
        elif state == "untracked":
            new.write_text("Untracked source.\n")
        else:
            source.write_text("Changed source.\n")
            if state in {"committed", "staged"}:
                inputs.git(repo, "add", str(source))
            if state == "committed":
                inputs.git(repo, "commit", "-qm", "Change fixture source")
        monkeypatch.chdir(repo)

        selected = incremental.select(
            store.root, [str(repo / inputs.SCOPE_NAME)], since_commit=revision
        )

        assert selected.changed == (
            [str(new)]
            if state in {"renamed", "untracked"}
            else [] if state == "deleted" else [str(source)]
        )
        assert selected.removed == (
            [str(source)] if state in {"deleted", "renamed"} else []
        )

    @pytest.mark.parametrize("direction", ["into", "out"])
    def test_scope_crossing_renames_only_affect_the_scoped_side(
        self, tmp_path, monkeypatch, direction
    ):
        repo = tmp_path / inputs.REPOSITORY_NAME
        inputs.repository(repo)
        store, paths = inputs.baseline(repo, (inputs.SCOPED_FIRST, "other/b.rst"))
        revision = inputs.commit(repo)
        old = paths[1 if direction == "into" else 0][0]
        new = repo / ("scope/new.rst" if direction == "into" else "other/new.rst")
        inputs.git(repo, "mv", str(old), str(new))
        monkeypatch.chdir(repo)

        selected = incremental.select(
            store.root, [str(repo / inputs.SCOPE_NAME)], since_commit=revision
        )

        assert selected.changed == ([str(new)] if direction == "into" else [])
        assert selected.removed == ([str(old)] if direction == "out" else [])

    @pytest.mark.parametrize(
        "failure", ["revision", "not_commit", "not_repo", "outside", "git_missing"]
    )
    def test_git_preflight_errors_do_not_mutate_build(
        self, tmp_path, monkeypatch, failure
    ):
        repo = tmp_path / inputs.REPOSITORY_NAME
        inputs.repository(repo)
        store, paths = inputs.baseline(repo)
        inputs.commit(repo)
        inputs.git(
            repo, "tag", "blob", inputs.git(repo, "hash-object", str(paths[0][0]))
        )
        revision = "HEAD"
        scope = [str(paths[0][0])]
        monkeypatch.chdir(repo)
        if failure == "revision":
            revision = inputs.UNKNOWN_REVISION
        elif failure == "not_commit":
            revision = "blob"
        elif failure == "not_repo":
            monkeypatch.chdir(tmp_path)
        elif failure == "outside":
            outside = tmp_path / "outside.rst"
            outside.write_text("Outside the repository.\n")
            scope = [str(outside)]
        else:
            monkeypatch.setenv("PATH", str(tmp_path / "no-tools"))
        before = inputs.evidence(store.root)

        with pytest.raises((ValueError, OSError)):
            incremental.select(store.root, scope, since_commit=revision)

        assert inputs.evidence(store.root) == before

    def test_non_rst_only_change_and_git_indirection_keep_trusted_sources_idle(
        self, tmp_path, monkeypatch
    ):
        repo = tmp_path / inputs.REPOSITORY_NAME
        git_directory = tmp_path / "git-directory"
        inputs.repository(repo, git_directory=git_directory)
        store, paths = inputs.baseline(repo)
        revision = inputs.commit(repo)
        (repo / "notes.txt").write_text("Not an input source.\n")
        monkeypatch.chdir(repo)

        assert (repo / ".git").is_file()

        selected = incremental.select(
            store.root, [str(paths[0][0])], since_commit=revision
        )

        assert selected.changed == selected.removed == []


# ---------------------------------------------------------------------------
# Incremental extraction through installed commands
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestIncrementalInstalledHistory:
    @pytest.mark.parametrize(
        "failure",
        [
            "revision",
            "both_modes",
            "check_unchanged_full",
            "check_unchanged_without_selection",
            "targeted",
            "empty_hint",
            "missing_scope",
            "outside_hint",
            "bad_inventory",
        ],
    )
    def test_installed_preflight_preserves_selection_and_all_prior_outputs(
        self, tmp_path, failure
    ):
        repo, build = tmp_path / inputs.REPOSITORY_NAME, tmp_path / inputs.BUILD_NAME
        inputs.repository(repo)
        source = repo / inputs.LESSON_NAME
        source.write_text(inputs.program())
        selection = build / inputs.SELECTION_NAME
        inputs.extract_cli(source, build, selection)
        inputs.commit(repo)
        scope, options = source, ["--since-commit", "HEAD"]
        handoff = ["--extracted_projects", selection]
        if failure == "check_unchanged_full":
            options = ["--check-unchanged"]
        elif failure == "check_unchanged_without_selection":
            handoff = []
            options.append("--check-unchanged")
        elif failure == "revision":
            options = ["--since-commit", inputs.UNKNOWN_REVISION]
        elif failure == "both_modes":
            options += ["--changed-files", str(source)]
        elif failure == "targeted":
            options += ["--code-block-at", "2"]
        elif failure == "empty_hint":
            options = ["--changed-files"]
        elif failure == "missing_scope":
            scope = repo / "missing-directory"
        elif failure == "outside_hint":
            outside = tmp_path / "outside.rst"
            outside.write_text("Outside this source scope.\n")
            options = ["--changed-files", str(outside)]
        else:
            inventory.Inventory(build).catalog_path.write_text("{")
        before = inputs.evidence(build)

        failed = run(
            "extract-code",
            "--build-dir",
            build,
            *handoff,
            scope,
            *options,
            cwd=repo
        )

        assert failed.returncode != 0
        assert "Traceback" not in failed.stdout + failed.stderr
        assert "error" in (failed.stdout + failed.stderr).lower()
        assert inputs.evidence(build) == before

    def test_noop_skips_actual_parse_chop_and_check_while_preserving_failed_baseline(
        self, tmp_path, monkeypatch
    ):
        repo, build = tmp_path / inputs.REPOSITORY_NAME, tmp_path / inputs.BUILD_NAME
        inputs.repository(repo)
        source, old, current = (
            repo / inputs.LESSON_NAME,
            build / "old.json",
            build / "current.json",
        )
        source.write_text(inputs.program(result=1))
        inputs.extract_cli(source, build, old)

        assert run("check-code", "--extracted_projects", old, cwd=repo).returncode == 1
        inputs.commit(repo)
        before = inputs.evidence(build)

        noop, counts = inputs.instrumented_extract(
            source, build, current, "--since-commit", "HEAD", cwd=repo
        )

        assert noop.returncode == 0, noop.stdout + noop.stderr
        assert counts == inputs.UNCHANGED_COUNTS
        selected = ep.ProjectsList.from_json_file(str(current))

        assert selected is not None
        assert selected.records == selected.sources == selected.projects == {}
        monkeypatch.setattr(
            check_projects,
            "check_block",
            lambda *args: pytest.fail("no-op checked a block"),
        )

        assert check_projects.check_projects(str(build), str(current)) is False
        assert (
            run("check-code", "--extracted_projects", current, cwd=repo).returncode == 0
        )
        inputs.assert_evidence_unchanged(before)

        assert set(inputs.evidence(build)) - set(before) == {current}

    def test_by_content_replays_saved_parser_warning_while_reporting_missing_input(self, tmp_path):
        source, missing = tmp_path / "chapter.rst", tmp_path / "removed.rst"
        chapter = inputs.program().split("Explanation.")[0].rstrip() + "\n"
        source.write_text(chapter)
        missing.write_text("Previously extracted prose.\n")
        build = tmp_path / "build"
        selection = build / "selection.json"

        def run_extraction():
            return inputs.instrumented_extract(source, build, selection, missing,
                                              "--by-content", "--check-unchanged", cwd=tmp_path)

        first, _ = run_extraction()
        assert first.returncode == 0, first.stdout + first.stderr
        warnings = [line for line in first.stdout.splitlines() if "explanatory section" in line]
        assert len(warnings) == 1
        missing.unlink()
        repeated, counts = run_extraction()
        assert repeated.returncode == 1
        assert [line for line in repeated.stdout.splitlines() if "explanatory section" in line] == warnings
        assert str(missing) in repeated.stdout
        assert counts == inputs.UNCHANGED_COUNTS
        entry = inventory.Inventory(build).sources[str(source)]
        assert entry["parser_warnings"] == warnings
        with pytest.raises(ValueError, match="Invalid parser warnings"):
            inventory.validate_sources({str(source): {**entry, "parser_warnings": warnings[0]}})

    def test_by_content_parses_only_changed_chapters_outside_git(self, tmp_path):
        chapters = tmp_path / "chapters"
        chapters.mkdir()
        a, b = chapters / "a.rst", chapters / "b.rst"
        a.write_text(inputs.program(project="First"))
        b.write_text(inputs.program(project="Second"))
        build = tmp_path / "build"
        selection = build / "selection.json"

        def run_extraction():
            result, counts = inputs.instrumented_extract(
                chapters, build, selection, "--by-content", "--check-unchanged", cwd=tmp_path)
            assert result.returncode == 0, result.stdout + result.stderr
            selected = ep.ProjectsList.from_json_file(str(selection))
            assert selected is not None and selected.records is not None
            assert set(selected.records) == {str(a), str(b)}
            return counts

        assert run_extraction()["parse"] == 2
        assert run_extraction() == inputs.UNCHANGED_COUNTS
        a.write_text(inputs.program(project="First", result=7))
        assert run_extraction() == {"parse": 1, "manual": 1, "compiler": 0}

    @pytest.mark.parametrize("mode", ["changed", "since"])
    def test_check_unchanged_selects_in_scope_records_without_extracting_them(
        self, tmp_path, mode
    ):
        repo, build = tmp_path / inputs.REPOSITORY_NAME, tmp_path / inputs.BUILD_NAME
        inputs.repository(repo)
        source = repo / inputs.LESSON_NAME
        outside = repo / "outside.rst"
        hint = repo / "hint.rst"
        hint.write_text("Prose only.")
        source.write_text(inputs.program(result=1))
        outside.write_text(inputs.program(project="Outside"))
        inputs.extract_cli(source, build, build / "seed.json")
        inputs.extract_cli(outside, build, build / "outside.json")
        inputs.extract_cli(hint, build, build / "hint.json")
        inputs.commit(repo)
        args = ([hint, "--changed-files", hint] if mode == "changed" else
                ["--since-commit", "HEAD"])
        selection = build / "selected.json"
        result, counts = inputs.instrumented_extract(
            source, build, selection, *args, "--check-unchanged", cwd=repo)
        assert result.returncode == 0, result.stdout + result.stderr
        current = ep.ProjectsList.from_json_file(str(selection))
        assert current is not None
        original = ep.ProjectsList.from_json_file(str(build / "seed.json"))
        assert original is not None
        assert current.records is not None and original.records is not None
        assert current.records[str(source)] == original.records[str(source)]
        assert str(outside) not in current.records
        expected_counts = dict(inputs.UNCHANGED_COUNTS, parse=int(mode == "changed"))
        assert counts == expected_counts
        assert run("check-code", "--extracted_projects", selection, cwd=repo).returncode == 1

    def test_same_occurrence_and_accumulated_context_match_fresh_actual_checking(
        self, tmp_path
    ):
        repo, build = tmp_path / inputs.REPOSITORY_NAME, tmp_path / "retained"
        inputs.repository(repo)
        source, other = (
            repo / inputs.SCOPE_NAME / inputs.LESSON_NAME,
            repo / inputs.OTHER_LESSON_NAME,
        )
        source.parent.mkdir()
        source.write_text(inputs.context_lesson((0, 1)))
        other.write_text(inputs.program("Unrelated"))
        inputs.extract_cli(source, build)
        inputs.extract_cli(other, build)

        assert run("check-code", "--build-dir", build, cwd=repo).returncode == 1
        inputs.assert_context_results(build, source, (0, 1), (0, 1))
        unrelated = inputs.source_records(build, other)[0][0]
        unrelated_bytes = all_bytes(unrelated.parent)
        unrelated_entry = copy.deepcopy(inventory.Inventory(build).sources[str(other)])
        inputs.commit(repo)
        versions = [
            (inputs.context_lesson((0, 1), repaired=True), (0, 1), (1, 0)),
            (inputs.context_lesson((2, 1), repaired=True), (2, 1), (1, 0)),
            (inputs.context_lesson((1,), repaired=True), (1,), (0,)),
            ("No supported blocks remain.\n", (), ()),
        ]

        for index, (contents, expected_values, expected_codes) in enumerate(versions):
            source.write_text(contents)
            selection = build / ("current-{}.json".format(index))

            changed, counts = inputs.instrumented_extract(
                source.parent, build, selection, "--since-commit", "HEAD", cwd=repo
            )

            assert changed.returncode == 0
            assert counts["parse"] == 1
            selected = ep.ProjectsList.from_json_file(str(selection))

            assert selected is not None
            assert selected.records is not None
            assert set(selected.records) == {str(source)}

            incremental_check = run(
                "check-code", "--extracted_projects", selection, cwd=repo
            )
            fresh = tmp_path / ("fresh-{}".format(index))
            fresh_selection = fresh / inputs.SELECTION_NAME
            inputs.extract_cli(source, fresh, fresh_selection)

            fresh_check = run(
                "check-code", "--extracted_projects", fresh_selection, cwd=repo
            )

            assert (
                incremental_check.returncode
                == fresh_check.returncode
                == (1 if index < 2 else 0)
            )
            inputs.assert_context_results(
                build, source, expected_values, expected_codes
            )

            assert inputs.semantic_state(build, source) == inputs.semantic_state(
                fresh, source
            )
            assert all(
                "source_index" not in row and "occurrence_id" not in row["block"]
                for row in inventory.Inventory(build).sources[str(source)]["records"].values()
            )

            assert all_bytes(unrelated.parent) == unrelated_bytes
            assert inventory.Inventory(build).sources[str(other)] == unrelated_entry

    @pytest.mark.parametrize("with_ledger", [False, True])
    def test_deleted_source_cleanup_cannot_be_resurrected_by_enrichment_or_noop(
        self, tmp_path, with_ledger
    ):
        repo, build = tmp_path / inputs.REPOSITORY_NAME, tmp_path / inputs.BUILD_NAME
        inputs.repository(repo)
        source = repo / inputs.LESSON_NAME
        source.write_text(inputs.program("Obsolete", result=1))
        inputs.extract_cli(source, build)

        assert run("check-code", "--build-dir", build, cwd=repo).returncode == 1
        old_path, _ = inputs.source_records(build)[0]
        inputs.commit(repo)
        if with_ledger:
            inventory.Inventory(build).invalidate_source(str(source))
        source.unlink()

        for index in range(2):
            selection = build / ("removed-{}.json".format(index))

            deleted, counts = inputs.instrumented_extract(
                repo, build, selection, "--since-commit", "HEAD", cwd=repo
            )

            assert deleted.returncode == 0
            assert counts == inputs.UNCHANGED_COUNTS
            assert not old_path.parent.exists()
            assert str(source) not in inventory.Inventory(build).sources
            selected = ep.ProjectsList.from_json_file(str(selection))

            assert selected is not None
            assert selected.records == selected.sources == {}
            selected.refresh_inventory(str(build))
            selected.to_json_file(str(selection))

            assert (
                run(
                    "check-code", "--extracted_projects", selection, cwd=repo
                ).returncode
                == 0
            )
            assert run("check-code", "--build-dir", build, cwd=repo).returncode == 0
            assert str(source) not in inventory.Inventory(build).sources

    @pytest.mark.parametrize("language", ["ada", "c"])
    def test_actual_full_refresh_force_and_noop_counts_are_separate(
        self, tmp_path, language
    ):
        repo, build = tmp_path / inputs.REPOSITORY_NAME, tmp_path / inputs.BUILD_NAME
        inputs.repository(repo)
        source = repo / inputs.LESSON_NAME
        source.write_text(inputs.program(language=language))
        inputs.extract_cli(source, build)
        inputs.commit(repo)
        selection = build / "forced.json"

        forced, counts = inputs.instrumented_extract(
            source,
            build,
            selection,
            "--force-extraction",
            "--since-commit",
            "HEAD",
            cwd=repo,
        )

        assert forced.returncode == 0
        assert counts["parse"] == 1
        assert counts["compiler" if language == "ada" else "manual"] == 1
        assert (
            run("check-code", "--extracted_projects", selection, cwd=repo).returncode
            == 0
        )
        before = inputs.evidence(build)

        noop, counts = inputs.instrumented_extract(
            source, build, build / "empty.json", "--since-commit", "HEAD", cwd=repo
        )

        assert noop.returncode == 0
        assert counts == inputs.UNCHANGED_COUNTS
        inputs.assert_evidence_unchanged(before)


# ---------------------------------------------------------------------------
# Cleaning up deleted sources
# ---------------------------------------------------------------------------

class TestDeletedSourceOwnership:
    @pytest.mark.parametrize(
        "state", ["current", "retained", "legacy", "foreign", "missing"]
    )
    def test_removal_reconciles_exact_ownership_without_adopting_deleted_sources(
        self, tmp_path, state
    ):
        store, paths = inputs.deletion_baseline(tmp_path, legacy=(state == "legacy"))
        source, reference, path, block = paths[0]
        unrelated = copy.deepcopy(store.sources[str(paths[1][0])])
        other_bytes = paths[1][2].read_bytes()
        if state == "retained":
            store.invalidate_source(str(source))
        elif state == "foreign":
            block.rst_file = str(tmp_path / "reassigned.rst")
            block.to_json_file(str(path))
        elif state == "missing":
            shutil.rmtree(path.parent)
        before = path.read_bytes() if path.exists() else None
        source.unlink()
        store.remove_source(str(source))

        assert str(source) not in inventory.Inventory(store.root).sources
        if state == "foreign":
            assert path.read_bytes() == before
        else:
            assert not path.parent.exists()

        assert store.sources[str(paths[1][0])] == unrelated
        assert paths[1][2].read_bytes() == other_bytes
        selected = store.selected_sources({})

        assert selected == {}
        assert str(source) not in inventory.Inventory(store.root).sources

    def test_unresolved_removal_retains_cleanup_authority_and_retries_after_repair(
        self, tmp_path
    ):
        store, paths = inputs.baseline(tmp_path)
        source, reference, path, _ = paths[0]
        original = path.read_bytes()
        path.unlink()

        with pytest.raises(ValueError, match="Obsolete owned record is unavailable"):
            store.remove_source(str(source))
        loaded = inventory.Inventory(store.root)

        assert loaded.sources[str(source)]["records"] == {}
        assert set(loaded.sources[str(source)]["retained_records"]) == {reference}
        path.write_bytes(original)
        loaded.remove_source(str(source))

        assert not path.parent.exists()
        assert str(source) not in loaded.sources

    def test_unknown_missing_source_does_not_publish_empty_state(self, tmp_path):
        store = inventory.Inventory(tmp_path / inputs.BUILD_NAME)
        store.remove_source(str(tmp_path / "never-owned.rst"))

        assert not store.path.exists()
