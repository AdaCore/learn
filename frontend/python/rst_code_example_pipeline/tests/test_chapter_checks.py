"""Exercise chapter completion through the extractor, checker and real tools."""

import json

import pytest

from rst_code_example_pipeline import cache, catalog, chapter_checks, check_projects, constants, incremental, inventory
from .identity_helpers import section, simple_program
from .inventory_helpers import extract_cli, records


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
