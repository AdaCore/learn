"""Exercise chapter completion through the extractor, checker and real tools."""

import json
import re

import pytest

from rst_code_example_pipeline import cache, catalog, chapter_checks, check_projects, constants, incremental, inventory
from .identity_helpers import section, simple_program
from .inventory_helpers import entry, extract_cli, records, sha


def syntax(project, text=None):
    return section(text or simple_program(), project=project, button="no_button")


def extract(source, build):
    selection = build / "selection.json"
    extract_cli(source, build, selection, "--by-content", "--check-unchanged")
    return selection


def chapter_results(store: catalog.Catalog, source):
    snapshot = store.chapter_results(str(source))
    assert snapshot is not None
    return snapshot


def check(build, selection=None, jobs=1):
    return check_projects.check_projects(str(build), str(selection) if selection else None,
                                        jobs=jobs, reuse_chapters=True)


@pytest.mark.toolchain
def test_complete_chapter_replays_errors_and_respects_current_diagnostic_mode(tmp_path, monkeypatch, capsys):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    # This successful program prints a line which --all-diagnostics maps back
    # to the chapter. Ordinary mode still displays the syntax error below.
    source.write_text(section('!main.c\n#include <stdio.h>\nint main(void) { puts("test.c:2:7: detail"); return 0; }',
                              project="Output") +
                      syntax("Invalid", "!main.c\nint value = missing;") +
                      section(simple_program(), project="Skipped", classes="c-nocheck", button="no_button"))
    selection = extract(source, build)
    monkeypatch.delenv("LIBRARY_PATH", raising=False)
    assert check(build, selection)
    default = capsys.readouterr().out
    assert "Failed to syntax check example" in default and "detail" not in default
    store = catalog.Catalog(build)
    evidence, members, receipt = chapter_results(store, source)
    assert receipt
    for reference, (_, result) in members.items():
        if result is not None:
            exported = json.loads((build / reference).with_name(constants.BLOCK_CHECKS_FILENAME).read_text())
            assert result["diagnostics"] == exported["diagnostics"]

    monkeypatch.setattr(check_projects, "force_checks", True)
    monkeypatch.setattr(check_projects, "all_diagnostics", True)
    assert check(build, selection)
    fresh_all = capsys.readouterr().out
    assert ":7: detail" in fresh_all
    monkeypatch.setattr(check_projects, "force_checks", False)

    def unexpected(*args, **kwargs):
        pytest.fail("A completed chapter scheduled a block check")

    monkeypatch.setattr(check_projects, "check_block", unexpected)
    monkeypatch.setattr(check_projects, "ProcessPoolExecutor", unexpected)
    assert check(build, selection, jobs=2)
    assert capsys.readouterr().out == fresh_all
    monkeypatch.setattr(check_projects, "all_diagnostics", False)
    assert check(build, selection)
    assert capsys.readouterr().out == default
    # Even a successful comparison cannot publish completion for retired results.
    with pytest.raises(catalog.ConflictError):
        store.set_chapter_complete(str(source), evidence, receipt)


@pytest.mark.toolchain
def test_prose_edit_shifts_reported_locations_and_preserves_saved_failure(tmp_path, capsys):
    source, build = tmp_path / "chapter.rst", tmp_path / "build"
    body = syntax("Example", "!main.c\nint value = example_diagnostic;")
    source.write_text(body)
    selection = extract(source, build)
    assert check(build, selection)
    original = capsys.readouterr().out
    assert "Failed to syntax check example" in original
    assert re.search(re.escape(str(source)) + r":\d+:\d+:.*example_diagnostic", original)
    store = catalog.Catalog(build)
    evidence, members, inputs = chapter_results(store, source)
    assert inputs
    (reference, (_, result)), = members.items()
    assert result is not None

    source.write_text("New introduction.\n\n" + body)
    extract(source, build)
    capsys.readouterr()
    assert check(build, selection)
    shifted = re.sub(re.escape(str(source)) + r":(\d+)",
                     lambda match: f"{source}:{int(match[1]) + 2}", original)
    assert capsys.readouterr().out == shifted
    new_evidence, members, new_inputs = chapter_results(store, source)
    assert new_evidence != evidence
    assert members[reference][1] == result
    assert new_inputs == inputs
    assert check(build, selection)
    assert capsys.readouterr().out == shifted


def test_by_content_hashes_original_newlines_even_when_the_block_is_unchanged(tmp_path):
    source, build = tmp_path / "chapter.rst", tmp_path / "build"
    original = syntax("Example").encode()
    source.write_bytes(original)
    extract(source, build)
    before = entry(build, source)
    assert before["source_hash"] == sha(original)

    converted = original.replace(b"\n", b"\r\n")
    source.write_bytes(converted)
    assert incremental.select(build, [str(source)], by_content=True).changed == [str(source)]
    extract(source, build)
    after = entry(build, source)
    assert after["source_hash"] == sha(converted)
    assert after["records"] == before["records"]
    assert not incremental.select(build, [str(source)], by_content=True).changed


@pytest.mark.toolchain
def test_stricter_column_limit_rechecks_an_unchanged_ada_chapter(tmp_path, monkeypatch, capsys):
    source, build = tmp_path / "chapter.rst", tmp_path / "build"
    source.write_text(section("procedure Main is\nbegin\n   null; -- This comment exceeds forty columns.\nend Main;",
                              "ada", "Example", "no_button", main="main.adb"))
    selection = extract(source, build)
    monkeypatch.setattr(check_projects, "max_columns", 100)
    assert not check(build, selection)
    store = catalog.Catalog(build)
    _, _, initial = chapter_results(store, source)
    assert initial
    capsys.readouterr()

    monkeypatch.setattr(check_projects, "max_columns", 40)
    assert check(build, selection)
    failure = capsys.readouterr().out
    assert "Failed to syntax check example" in failure
    _, _, strict = chapter_results(store, source)
    assert strict and strict != initial

    def unexpected(*args):
        pytest.fail("A completed chapter repeated its check with the same column limit")

    monkeypatch.setattr(check_projects, "check_block", unexpected)
    assert check(build, selection)
    assert capsys.readouterr().out == failure


@pytest.mark.toolchain
def test_interrupted_chapter_dispatches_only_unfinished_examples(tmp_path, monkeypatch):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(syntax("First") + syntax("Second"))
    selection = extract(source, build)
    actual = check_projects.check_block
    store = catalog.Catalog(build)
    calls = []

    def interrupted(block, path):
        if calls:
            raise KeyboardInterrupt
        calls.append(block.project)
        return actual(block, path)

    monkeypatch.setattr(check_projects, "check_block", interrupted)
    with pytest.raises(KeyboardInterrupt):
        check(build, selection)
    _, members, receipt = chapter_results(store, source)
    assert receipt is None
    assert sum(result is not None for _, result in members.values()) == 1

    def counted(block, path):
        calls.append(block.project)
        return actual(block, path)

    monkeypatch.setattr(check_projects, "check_block", counted)
    assert not check(build, selection)
    assert calls == ["First", "Second"]
    assert chapter_results(store, source)[2]
    assert not check(build, selection)
    assert calls == ["First", "Second"]


@pytest.mark.toolchain
def test_header_edit_invalidates_only_its_consumer_in_completed_chapter(tmp_path, monkeypatch, capsys):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    header = tmp_path / "answer.h"
    monkeypatch.setenv("CPATH", str(tmp_path))
    header.write_text("#define ANSWER 1\n")
    source.write_text(syntax("Consumer", "!main.c\n#include <answer.h>\nint value[ANSWER];") + syntax("Independent"))
    selection = extract(source, build)
    assert not check(build, selection)
    assert chapter_results(catalog.Catalog(build), source)[2]
    header.write_text("#define ANSWER -1\n")
    assert not incremental.select(build, [str(source)], by_content=True).changed
    calls = []
    actual = check_projects.check_block

    def counted(block, path):
        calls.append(block.project)
        return actual(block, path)

    monkeypatch.setattr(check_projects, "check_block", counted)
    assert check(build, selection)
    diagnostics = capsys.readouterr().out
    assert "Failed to syntax check example" in diagnostics
    assert calls == ["Consumer"]
    assert check(build, selection)
    assert calls == ["Consumer"]
    assert capsys.readouterr().out == diagnostics


@pytest.mark.toolchain
def test_unsupported_gnat_switch_checks_normally_without_marking_complete(tmp_path):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(".. code:: ada project=Demo switches=Compiler(-gnatwa) no_button\n\n"
                      "   procedure Demo is begin null; end Demo;\n\nProse.\n")
    selection = extract(source, build)
    for _ in range(2):
        assert not check(build, selection)
        assert chapter_results(catalog.Catalog(build), source)[2] is None


@pytest.mark.toolchain
def test_stale_queued_declarations_report_failure_after_reextraction(tmp_path, monkeypatch, capsys):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(syntax("Good"))
    selection = extract(source, build)
    assert not check(build, selection)
    old = check_projects.get_projects(str(build), str(selection))
    source.write_text("Inserted prose.\n\n" + source.read_text())
    extract(source, build)
    assert not check(build, selection)
    monkeypatch.setattr(check_projects, "get_projects", lambda *args: old)
    assert check(build, selection)
    assert "changed" in capsys.readouterr().out


@pytest.mark.toolchain
def test_empty_source_is_complete_and_an_incomplete_selection_cannot_certify_it(tmp_path):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text("Prose only.\n")
    selection = extract(source, build)
    assert not check(build, selection)
    store = catalog.Catalog(build)
    assert chapter_results(store, source)[2]
    source.write_text(syntax("First") + syntax("Second"))
    extract(source, build)
    path, _ = records(build)[0]
    selection.write_text(json.dumps({"projects": {}, "records": {str(source): [path.relative_to(build).as_posix()]}}))
    assert not check(build, selection)
    assert chapter_results(store, source)[2] is None


@pytest.mark.toolchain
def test_chapters_share_only_required_versions_and_skip_block_fingerprints(tmp_path, monkeypatch):
    build = tmp_path / "build"
    for project in ("First", "Second"):
        source = tmp_path / (project + ".rst")
        source.write_text(syntax(project))
        extract(source, build)
    assert not check(build)
    calls = []
    probe = chapter_checks.subprocess.check_output

    def counted(command, **options):
        calls.append(command)
        return probe(command, **options)

    monkeypatch.setattr(chapter_checks.subprocess, "check_output", counted)
    monkeypatch.setattr(cache, "fingerprint", lambda *args: pytest.fail("rechecked a complete block"))
    assert not check(build)
    assert len(calls) == 1
    assert "gcc" in calls[0][0] and calls[0][1:] == ["--version"]


@pytest.mark.toolchain
@pytest.mark.parametrize("damage", ["missing-summary", "missing-last-success"])
def test_reused_result_repairs_a_missing_inventory_summary(tmp_path, damage):
    source, build = tmp_path / "chapter.rst", tmp_path / "build"
    source.write_text(syntax("Example"))
    selection = extract(source, build)
    assert not check(build, selection)
    store = inventory.Inventory(build)
    reference, row = next(iter(store.sources[str(source)]["records"].items()))
    previous = row["check"]
    result = store.catalog.result(reference)
    assert previous["status_ok"] is True
    if damage == "missing-summary":
        row["check"] = None
    else:
        row["check"] = {key: value for key, value in previous.items() if key != "last_successful"}
    store.save()
    assert not check(build, selection)
    assert store.catalog.result(reference) == result
    assert inventory.Inventory(build).sources[str(source)]["records"][reference]["check"] == previous


@pytest.mark.toolchain
def test_parallel_run_replays_siblings_while_restoring_a_missing_log(tmp_path, monkeypatch, capsys):
    monkeypatch.delenv("LIBRARY_PATH", raising=False)
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(syntax("Alpha", "!main.c\nint value = missing;") +
                      section(simple_program(), project="Beta") +
                      section(simple_program(), project="Gamma", classes="c-nocheck", button="no_button"))
    selection = extract(source, build)
    assert check(build, selection)
    capsys.readouterr()
    paths = {block.project: path for path, block in records(build)}
    failed = paths["Alpha"].with_name(constants.BLOCK_CHECKS_FILENAME)
    before = failed.read_bytes()
    log = paths["Beta"].with_name("run.log")
    log.unlink()
    submitted = []
    submit = check_projects.ProcessPoolExecutor.submit

    def track_submission(pool, worker, block, path, options):
        submitted.append(block.project)
        return submit(pool, worker, block, path, options)

    monkeypatch.setattr(check_projects.ProcessPoolExecutor, "submit", track_submission)
    monkeypatch.setattr(check_projects, "verbose", True)
    assert check(build, selection, jobs=2)
    assert submitted == ["Beta"]
    output = capsys.readouterr().out
    assert output.count("already checked") == 1
    assert "Failed to syntax check example" in output
    assert "Skipping code block at " in output
    assert output.index("already checked") < output.index("Checking project Beta") < output.index("Skipping code block")
    assert log.is_file()
    assert failed.read_bytes() == before
    assert chapter_results(catalog.Catalog(build), source)[2]


@pytest.mark.toolchain
@pytest.mark.parametrize("damage", ["missing-gcc", "failed-version", "unresolved-include"])
def test_unidentifiable_compiler_inputs_cannot_replay_a_previous_success(tmp_path, monkeypatch, damage):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    header = tmp_path / "external.h"
    header.write_text("int a;\n")
    monkeypatch.setenv("CPATH", str(tmp_path))
    source.write_text(syntax("Example", "!main.c\n#include <external.h>"))
    selection = extract(source, build)
    assert not check(build, selection)
    assert chapter_results(catalog.Catalog(build), source)[2]
    actual = check_projects.check_block
    calls = []

    def counted(block, path):
        calls.append(block.project)
        return actual(block, path)

    monkeypatch.setattr(check_projects, "check_block", counted)
    if damage == "missing-gcc":
        resolve = chapter_checks.toolchain_setup.executable
        monkeypatch.setattr(chapter_checks.toolchain_setup, "executable",
                            lambda name, env: None if name == "gcc" else resolve(name, env))
    elif damage == "failed-version":
        probe = chapter_checks.subprocess.check_output

        def failed_version(command, **options):
            if command[-1] == "--version" and "gcc" in command[0]:
                raise OSError("version unavailable")
            return probe(command, **options)

        monkeypatch.setattr(chapter_checks.subprocess, "check_output", failed_version)
    else:
        header.unlink()
    assert check(build, selection) == (damage != "failed-version")
    assert calls == ["Example"]
    assert chapter_results(catalog.Catalog(build), source)[2] is None


@pytest.mark.toolchain
def test_concurrent_invalidation_prevents_reporting_a_complete_chapter(tmp_path, monkeypatch, capsys):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(syntax("Example"))
    selection = extract(source, build)
    assert not check(build, selection)
    real_snapshot = catalog.Catalog.chapter_results
    observations = []

    def invalidate_before_replay(store, name):
        if observations:
            state = inventory.Inventory(build)
            state.sources[name]["complete"] = False
            state.save()
        observations.append(name)
        return real_snapshot(store, name)

    monkeypatch.setattr(catalog.Catalog, "chapter_results", invalidate_before_replay)
    assert check(build, selection)
    assert observations == [str(source), str(source)]
    assert "Chapter changed during checking" in capsys.readouterr().out
    assert not check(build, selection)  # Incomplete extraction uses ordinary checks.


def test_empty_catalog_free_build_can_request_chapter_reuse(tmp_path):
    assert not check(tmp_path)
    assert not catalog.Catalog(tmp_path).exists


@pytest.mark.toolchain
@pytest.mark.parametrize("damage", ["legacy", "bad-events", "bad-position", "retired"])
def test_chapter_checks_treat_legacy_and_invalid_catalog_evidence_differently(tmp_path, damage, capsys):
    import sqlite3
    from .catalog_helpers import replace_result_payload

    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(syntax("Example"))
    selection = extract(source, build)
    assert not check(build, selection)
    state = catalog.Catalog(build)
    _, members, receipt = chapter_results(state, source)
    assert receipt
    reference, (_, result) = next(iter(members.items()))
    if damage == "legacy":
        del result["diagnostics"]
        replace_result_payload(state, reference, result)
        assert not check(build, selection)
        restored = state.result(reference)
        assert restored is not None and restored["diagnostics"] == []
        assert restored["timestamp"] > result["timestamp"]
    else:
        if damage == "retired":
            with sqlite3.connect(state.path) as connection:
                connection.execute("UPDATE results SET generation=generation+1")
            expected = "retired record"
        else:
            result["diagnostics"] = ("invalid" if damage == "bad-events" else
                                     [{"kind": "diagnostic", "message": "error", "line": 1}])
            replace_result_payload(state, reference, result)
            expected = "Invalid saved diagnostic"
        with pytest.raises(catalog.CatalogError, match=expected):
            state.chapter_results(str(source))
        assert check(build, selection)
        assert expected in capsys.readouterr().out
