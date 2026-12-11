"""Reconcile public examples by complete current content after ambiguous edits.

These histories deliberately make source position and surrounding block counts
unreliable. Expected membership comes from a fresh full extraction, while the
partial run must publish only its requested example and keep checked evidence
for examples that still exist.
"""

import inspect
import json
from pathlib import Path
import shutil

import pytest

from rst_code_example_pipeline import blocks, identities
from rst_code_example_pipeline.inventory import Inventory
from .inventory_helpers import sha
from .identity_helpers import (
    all_bytes,
    check_command,
    printed_program,
    extract_command,
    records,
    run,
    section,
    simple_program,
)


def lesson(values, project="Example"):
    return "".join(
        section(simple_program().replace("return 0", f"return {value}"),
                project=project, button="no_button", classes="c-nocheck")
        for value in values
    )


def by_value(build):
    found = {}
    for path, block in records(build):
        value = int(block.text.split("return ")[1].split(";")[0])
        found[value] = (path, block)
    return found


def successful(source, build, **options):
    result = extract_command(source, build, **options)
    assert result.returncode == 0, result.stdout + result.stderr
    return by_value(build)


def selected_line(source, value):
    return next(
        block.line_start + 1
        for block in blocks.Block.get_blocks_from_rst(str(source), source.read_text())
        if isinstance(block, blocks.CodeBlock) and f"return {value};" in block.text
    )


def assert_private_names_absent(value):
    if isinstance(value, dict):
        assert not {"occurrence_id", "source_index", "project_sha256"} & value.keys()
        for child in value.values():
            assert_private_names_absent(child)
    elif isinstance(value, list):
        for child in value:
            assert_private_names_absent(child)


# ---------------------------------------------------------------------------
# Ambiguous source edits cannot invent continuity between old and current blocks
# ---------------------------------------------------------------------------

@pytest.mark.parametrize("targeted", [False, True], ids=["full", "selected"])
@pytest.mark.parametrize(
    "before,after,selected,kept",
    [
        ((10, 20, 30), (11, 10, 21, 30, 31), 21, {10, 30}),
        ((10, 20), (21, 31), 21, set()),
        ((10, 20, 30), (10, 30), 30, {10}),
        ((10, 20, 30), (30, 21, 10), 21, {10, 30}),
        ((10, 20), (21, 10), 21, {10}),
        ((10,), (21, 10), 10, set()),
    ],
    ids=["edit-with-surrounding-insertions", "equal-sized-replacement",
         "removed-middle", "reorder-and-edit", "old-md5-now-belongs-to-other-block",
         "select-new-block-with-old-md5"],
)
def test_current_md5_set_controls_cleanup_and_preserves_current_evidence(
    tmp_path, before, after, selected, kept, targeted
):
    source, build, fresh = tmp_path / "lesson.rst", tmp_path / "build", tmp_path / "fresh"
    source.write_text(lesson(before))
    original = successful(source, build)
    evidence = {}
    for value in kept:
        path, _ = original[value]
        (path.parent / "run.log").write_text(f"checked {value}\n")
        evidence[value] = all_bytes(path.parent)
    source.write_text(lesson(after))
    expected = successful(source, fresh)
    selection = build / "selection.json"
    options = {"manifest": selection}
    if targeted:
        options["line"] = selected_line(source, selected)
    current = successful(source, build, **options)
    wanted = kept | {selected} if targeted else set(after)
    assert set(current) == wanted
    for value, (path, block) in current.items():
        fresh_path, fresh_block = expected[value]
        assert path.parent.name == block.accumulated_text_hash_short == fresh_block.accumulated_text_hash_short
        assert len(path.parent.name) == 32
        assert path.relative_to(build) == fresh_path.relative_to(fresh)
        assert (path.parent / "main.c").read_bytes() == (fresh_path.parent / "main.c").read_bytes()
    for value, (path, _) in original.items():
        if value not in after:
            assert not path.parent.exists()
    for value, saved in evidence.items():
        path, _ = current[value]
        # Current diagnostic coordinates can change, while actual inputs and
        # previously observed checking output must survive unchanged.
        assert {name: contents for name, contents in all_bytes(path.parent).items()
                if name != "block_info.json"} == {
                    name: contents for name, contents in saved.items()
                    if name != "block_info.json"}
    public = json.loads(selection.read_text())
    assert_private_names_absent(public)
    if targeted:
        assert public["records"] == {
            str(source): [current[selected][0].relative_to(build).as_posix()]
        }
    else:
        assert set(public["records"]) == {str(source)}
        assert set(public["records"][str(source)]) == {
            path.relative_to(build).as_posix() for path, _ in current.values()
        }
    stored = Inventory(build).sources[str(source)]
    assert_private_names_absent(stored)
    references = set(stored["records"]) | set(stored.get("retained_records", {}))
    assert references <= {path.relative_to(build).as_posix() for path, _ in current.values()}
    repeated = successful(source, build, **options)
    assert set(repeated) == wanted


def test_targeted_preflight_failure_preserves_all_prior_project_outputs(tmp_path):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(lesson((10, 20, 30)))
    previous = successful(source, build)
    for value, (path, _) in previous.items():
        (path.parent / "run.log").write_text(f"checked {value}\n")
    saved = {path: all_bytes(path.parent) for path, _ in previous.values()}
    source.write_text(lesson((11, 21)) + section("not a source filename", classes="c-nocheck"))
    result = extract_command(source, build, line=selected_line(source, 21))
    assert result.returncode != 0, result.stdout + result.stderr
    assert set(by_value(build)) == set(previous)
    for path, snapshot in saved.items():
        assert all_bytes(path.parent) == snapshot


# ---------------------------------------------------------------------------
# Removed identities are absent from the public model and persistent descriptions
# ---------------------------------------------------------------------------

@pytest.mark.parametrize("field", ["occurrence_id", "source_index"])
def test_removed_fields_are_rejected_in_saved_block_descriptions(tmp_path, field):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(lesson((10,)))
    path, block = successful(source, build)[10]
    assert field not in inspect.signature(blocks.CodeBlock).parameters
    assert field not in vars(block)
    assert not hasattr(identities, field)
    value = json.loads(path.read_text())
    value[field] = "a" * 64 if field == "occurrence_id" else 0
    path.write_text(json.dumps(value))
    assert blocks.CodeBlock.from_json_file(str(path)) is None


def test_all_saved_json_and_catalog_payloads_omit_removed_identifiers(tmp_path):
    import sqlite3

    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(lesson((10, 20)))
    successful(source, build)
    source.write_text(lesson((10, 21, 30)))
    successful(source, build, line=selected_line(source, 21), manifest=build / "custom.json")
    for path in build.rglob("*.json"):
        assert_private_names_absent(json.loads(path.read_text()))
    with sqlite3.connect(build / ".rst_pipeline" / "catalog.sqlite3") as connection:
        for table in ("sources", "records", "retained", "results"):
            columns = {row[1] for row in connection.execute(f"PRAGMA table_info({table})")}
            assert not {"occurrence_id", "source_index", "project_sha256"} & columns
            for (payload,) in connection.execute(f"SELECT payload FROM {table}"):
                assert_private_names_absent(json.loads(payload))


@pytest.mark.parametrize("targeted", [False, True])
def test_removed_project_is_cleaned_when_a_selected_project_is_renamed(tmp_path, targeted):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(lesson((10,), "Old") + lesson((20,), "Kept"))
    previous = successful(source, build)
    old_path = previous[10][0]
    kept_path = previous[20][0]
    (kept_path.parent / "run.log").write_text("kept checking evidence")
    kept = all_bytes(kept_path.parent)
    source.write_text(lesson((11,), "New") + lesson((20,), "Kept"))
    options = {"line": selected_line(source, 11)} if targeted else {}
    current = successful(source, build, **options)
    assert set(current) == {11, 20}
    assert current[11][1].project == "New"
    assert not old_path.parent.exists()
    assert all_bytes(kept_path.parent) == kept


@pytest.mark.parametrize("old_first", [False, True])
def test_moved_project_changes_owner_only_within_a_full_source_scope(tmp_path, old_first):
    build = tmp_path / "build"
    old, new = tmp_path / "records.rst", tmp_path / "arrays.rst"
    body = lesson((10,), "Move")
    old.write_text(body)
    new.write_text("Arrays.\n")
    successful(old, build)
    new.write_text(body)
    old.write_text("Records.\n")

    partial = extract_command(new, build)
    assert partial.returncode != 0
    assert "Duplicate complete example" in partial.stdout + partial.stderr
    sources = (old, new) if old_first else (new, old)
    result = run("extract-code", "--build-dir", build, *sources, cwd=tmp_path)
    assert result.returncode == 0, result.stdout + result.stderr
    assert by_value(build)[10][1].rst_file == str(new)
    old.write_text(body)
    duplicate = run("extract-code", "--build-dir", build, *sources, cwd=tmp_path)
    assert duplicate.returncode != 0
    assert "Duplicate complete example" in duplicate.stdout + duplicate.stderr


def test_move_after_targeted_extraction_retained_only_ownership(tmp_path):
    build = tmp_path / "build"
    old, new = tmp_path / "records.rst", tmp_path / "arrays.rst"
    move = lesson((10,), "Move")
    old.write_text(move + lesson((20,), "Other"))
    original = successful(old, build)[10][0]
    old.write_text(move + lesson((21,), "Other"))
    successful(old, build, line=selected_line(old, 21))
    old.write_text(lesson((21,), "Other"))
    new.write_text(move)
    entry = Inventory(build).sources[str(old)]
    assert original.relative_to(build).as_posix() in entry["retained_records"]

    result = run("extract-code", "--build-dir", build, new, old, cwd=tmp_path)
    assert result.returncode == 0, result.stdout + result.stderr
    assert by_value(build)[10][1].rst_file == str(new)


@pytest.mark.parametrize("old_keeps_example", [False, True])
def test_transfer_checks_the_examples_still_in_the_former_owners_project(tmp_path, old_keeps_example):
    build = tmp_path / "build"
    old, new = tmp_path / "records.rst", tmp_path / "arrays.rst"
    old.write_text(lesson((10,), "Shared"))
    successful(old, build)
    remaining = (10, 20) if old_keeps_example else (20,)
    old.write_text(lesson(remaining, "Shared"))
    new.write_text(lesson((10,), "Shared"))

    # The new source is processed first, while the catalog still names the old owner.
    result = run("extract-code", "--build-dir", build, new, old, cwd=tmp_path)
    if old_keeps_example:
        assert result.returncode != 0
        assert "Duplicate complete example" in result.stdout + result.stderr
        expected_owner = old
    else:
        assert result.returncode == 0, result.stdout + result.stderr
        expected_owner = new
    current = by_value(build)
    assert current[10][1].rst_file == str(expected_owner)
    assert current[20][1].rst_file == str(old)
    owner = Inventory(build).sources[str(expected_owner)]
    assert current[10][0].relative_to(build).as_posix() in owner["records"]


def test_restored_directory_without_a_catalog_record_cannot_transfer_ownership(tmp_path):
    build = tmp_path / "build"
    old, new = tmp_path / "records.rst", tmp_path / "arrays.rst"
    old.write_text(lesson((10, 20)))
    original = successful(old, build)[10][0]
    reference = original.relative_to(build).as_posix()
    backup = tmp_path / "backup"
    shutil.copytree(original.parent, backup)
    old.write_text(lesson((20,)))
    successful(old, build)
    assert not original.parent.exists()
    assert reference not in Inventory(build).sources[str(old)]["records"]

    shutil.copytree(backup, original.parent)
    new.write_text(lesson((10,)))
    result = run("extract-code", "--build-dir", build, new, old, cwd=tmp_path)
    assert result.returncode != 0
    assert "Duplicate complete example" in result.stdout + result.stderr
    assert reference not in Inventory(build).sources[str(new)]["records"]


def test_cleanup_after_targeted_extraction_removes_retired_generated_files(tmp_path):
    build, source = tmp_path / "build", tmp_path / "lesson.rst"
    move = lesson((10,), "Move")
    source.write_text(move + lesson((20,), "Other"))
    previous = successful(source, build)[10][0]
    source.write_text(move + lesson((21,), "Other"))
    successful(source, build, line=selected_line(source, 21))
    source.write_text(lesson((21,), "Other"))
    successful(source, build)
    assert not previous.parent.exists()
    assert not (previous.parent.parent / "latest").exists()


def test_move_from_legacy_public_records_without_inventory(tmp_path):
    build = tmp_path / "build"
    old, new = tmp_path / "records.rst", tmp_path / "arrays.rst"
    move = lesson((10,), "Move")
    old.write_text(move)
    successful(old, build)
    for name in ("catalog.sqlite3", "inventory.json"):
        (build / ".rst_pipeline" / name).unlink()
    old.write_text("Records.")
    new.write_text(move)
    result = run("extract-code", "--build-dir", build, new, old, cwd=tmp_path)
    assert result.returncode == 0, result.stdout + result.stderr
    assert by_value(build)[10][1].rst_file == str(new)


def test_dotted_project_has_its_own_latest_directory(tmp_path):
    build, source = tmp_path / "build", tmp_path / "chapter.rst"
    child = lesson((20,), "Parent.Child")
    source.write_text(lesson((10,), "Parent") + child)
    successful(source, build)
    source.write_text(child)
    successful(source, build)
    assert not (build / "projects/Parent/latest").exists()
    assert (build / "projects/Parent/Child/latest/main.c").is_file()


def test_latest_cleanup_uses_files_recorded_by_the_catalog(tmp_path):
    build = tmp_path / "build"
    source = tmp_path / "lesson.rst"
    source.write_text(lesson((10,), "Old"))
    old = successful(source, build)[10][0]
    latest = old.parent.parent / "latest"
    (latest / "main.c").write_text("private replacement")
    metadata = json.loads(old.read_text())
    metadata["effective_sources"] = identities.source_snapshot(latest, ["main.c"])
    old.write_text(json.dumps(metadata))

    source.write_text(lesson((20,), "New"))
    successful(source, build)
    assert (latest / "main.c").read_text() == "private replacement"


@pytest.mark.parametrize("edited", [False, True], ids=["matches", "changed"])
def test_cleanup_after_legacy_import_requires_verified_generated_bytes(tmp_path, edited):
    source, build = tmp_path / "chapter.rst", tmp_path / "build"
    source.write_text(lesson((10,), "Old"))
    old = successful(source, build)[10][0]
    latest = old.parent.parent / "latest/main.c"
    original = latest.read_bytes()
    # Import the public metadata and the files actually present in a legacy build.
    for name in ("catalog.sqlite3", "inventory.json"):
        (build / ".rst_pipeline" / name).unlink()
    contents = b"different bytes" if edited else original
    (old.parent / "main.c").write_bytes(contents)
    store = Inventory(build)
    store.save()
    record = store.sources[str(source)]["records"][old.relative_to(build).as_posix()]
    assert record["block"]["effective_sources"]["main.c"] == sha(original)
    assert record["files"]["main.c"] == sha(contents)
    source.write_text(lesson((20,), "New"))
    successful(source, build)
    assert not old.parent.exists()
    if edited:
        assert latest.read_bytes() == original
    else:
        assert not latest.parent.exists()


@pytest.mark.parametrize("entry_kind", ["directory", "symlink"])
def test_retired_project_preserves_nonregular_entries_in_latest(tmp_path, entry_kind):
    source, build = tmp_path / "chapter.rst", tmp_path / "build"
    source.write_text(lesson((10,), "Old"))
    old = successful(source, build)[10][0]
    latest = old.parent.parent / "latest"
    generated = latest / "main.c"
    replacement = tmp_path / "replacement.c"
    if entry_kind == "symlink":
        replacement.write_bytes(generated.read_bytes())
        generated.unlink()
        generated.symlink_to(replacement)
    else:
        (latest / "notes").mkdir()
        (latest / "notes/private.txt").write_text("keep")

    source.write_text(lesson((20,), "New"))
    successful(source, build)
    assert not old.parent.exists()
    if entry_kind == "symlink":
        assert generated.is_symlink() and generated.resolve() == replacement
    else:
        assert (latest / "notes/private.txt").read_text() == "keep"


@pytest.mark.parametrize("foreign_file", [False, True])
def test_retired_latest_requires_exact_generated_contents(tmp_path, foreign_file):
    build = tmp_path / "build"
    source = tmp_path / "lesson.rst"
    source.write_text(lesson((10,), "Old"))
    old = successful(source, build)[10][0]
    latest = old.parent.parent / "latest"
    assert latest.is_dir()
    if foreign_file:
        (latest / "notes").write_text("private")
    source.write_text(lesson((20,), "New"))
    successful(source, build)
    assert latest.exists() == foreign_file
    if foreign_file:
        assert (latest / "notes").read_text() == "private"


@pytest.mark.toolchain
def test_targeted_surrounding_insertions_preserve_real_warm_results(tmp_path):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    def contents(messages):
        return "".join(section(printed_program(message)) for message in messages)
    source.write_text(contents(["First", "Middle", "Last"]))
    extracted = extract_command(source, build)
    assert extracted.returncode == 0, extracted.stdout + extracted.stderr
    checked = check_command(build=build, cwd=tmp_path)
    assert checked.returncode == 0, checked.stdout + checked.stderr
    prior = records(build)
    first, obsolete, last = prior
    evidence = {
        path: {name: data for name, data in all_bytes(path.parent).items()
               if name != "block_info.json"}
        for path, _ in [first, last]
    }
    source.write_text(contents(["Before", "First", "Edited", "Last", "After"]))
    selected = next(block for block in blocks.Block.get_blocks_from_rst(str(source), source.read_text())
                    if isinstance(block, blocks.CodeBlock) and '"Edited"' in block.text)
    selection = build / "selected.json"
    changed = extract_command(source, build, manifest=selection, line=selected.line_start + 1)
    assert changed.returncode == 0, changed.stdout + changed.stderr
    assert len(records(build)) == 3
    assert not obsolete[0].parent.exists()
    for path, saved in evidence.items():
        assert {name: data for name, data in all_bytes(path.parent).items()
                if name != "block_info.json"} == saved
    checked_selection = check_command(manifest=selection, cwd=tmp_path)
    assert checked_selection.returncode == 0, checked_selection.stdout + checked_selection.stderr
    current = records(build)
    assert sorted((path.parent / "run.log").read_text().strip() for path, _ in current) == [
        "Edited", "First", "Last"]
    warm = check_command(build=build, verbose=True, cwd=tmp_path)
    assert warm.returncode == 0, warm.stdout + warm.stderr
    assert warm.stdout.count("already checked") == 3
    for path, saved in evidence.items():
        assert {name: data for name, data in all_bytes(path.parent).items()
                if name != "block_info.json"} == saved


@pytest.mark.parametrize("targeted", [False, True], ids=["full", "selected"])
@pytest.mark.parametrize("metadata_change", ["diagnostic-lines", "foreign-public-md5"])
def test_cli_cleanup_uses_public_md5_and_source_project_instead_of_diagnostic_lines(
    tmp_path, targeted, metadata_change
):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(lesson((10,)))
    old_path, old = successful(source, build)[10]
    value = json.loads(old_path.read_text())
    if metadata_change == "diagnostic-lines":
        value["line_start"] += 100
        value["line_end"] += 100
    else:
        value["accumulated_text_hash_short"] = "b" * 32
    old_path.write_text(json.dumps(value))
    (old_path.parent / "run.log").write_text("existing owner evidence")
    saved = all_bytes(old_path.parent)
    source.write_text(lesson((21,)))
    options = {"line": selected_line(source, 21)} if targeted else {}
    result = extract_command(source, build, **options)
    assert result.returncode == 0, result.stdout + result.stderr
    if metadata_change == "diagnostic-lines":
        assert not old_path.parent.exists()
    else:
        assert all_bytes(old_path.parent) == saved
    assert any(block.accumulated_text_hash_short != old.accumulated_text_hash_short and "return 21;" in block.text
               for _, block in records(build))


def test_targeted_alias_project_cannot_overwrite_the_first_projects_output(tmp_path):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(lesson((10,), "A.B"))
    first = successful(source, build)[10][0]
    (first.parent / "run.log").write_text("saved A.B checking evidence")
    saved = all_bytes(first.parent)
    source.write_text(lesson((10,), "A.B") + lesson((10,), "A/B"))
    parsed = [block for block in blocks.Block.get_blocks_from_rst(str(source), source.read_text())
              if isinstance(block, blocks.CodeBlock)]
    changed = extract_command(source, build, line=parsed[1].line_start + 1)
    assert changed.returncode != 0, changed.stdout + changed.stderr
    assert "Duplicate complete example" in changed.stdout
    assert all_bytes(first.parent) == saved
    assert len(records(build)) == 1
