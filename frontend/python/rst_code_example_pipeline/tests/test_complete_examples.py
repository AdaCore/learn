"""Complete public references and source ownership without hidden block identities."""

import copy
import hashlib
import json
import shutil

import pytest

from rst_code_example_pipeline import blocks, extract_projects, identities
from rst_code_example_pipeline.inventory import Inventory
from .identity_helpers import block, context_source, records, section, simple_program


def extract(source, build, monkeypatch):
    build.mkdir(exist_ok=True)
    monkeypatch.chdir(build)
    return extract_projects.analyze_file(str(source))


def test_independent_encoding_vector(tmp_path):
    example = block(tmp_path / "lesson.rst")
    (tmp_path / "a.h").write_bytes(b"A\x00\r\n")
    (tmp_path / "b.c").write_bytes(b"B\n")
    settings = b'{"buttons":["run"],"classes":[],"compile_it":true,"compiler_switches":[],"gnat_version":[],"gnatprove_version":[],"gprbuild_version":[],"language":"c","main_file":"main.c","manual_chop":true,"no_check":false,"project_filename":null,"project_main_file":null,"prove_it":false,"run_it":true,"spark_project_filename":null,"syntax_only":false}'

    def frame(value):
        return len(value).to_bytes(8, "big") + value

    expected = (
        b"rst-code-example\x00v1\x00"
        + frame(settings)
        + frame(b"a.h")
        + frame(b"A\x00\r\n")
        + frame(b"b.c")
        + frame(b"B\n")
    )
    actual = identities.example_bytes(tmp_path, example, ["b.c", "a.h", "b.c"])
    assert actual == expected
    assert hashlib.md5(actual).hexdigest() == "cbf5ba7f92eb737a6e881cddcfbe6cde"


@pytest.mark.parametrize("change", ["name", "bytes", "settings", "generated"])
def test_each_input_changes_the_reference(tmp_path, change):
    example = block(tmp_path / "lesson.rst")
    (tmp_path / "main.c").write_bytes(b"int main(void) {return 0;}\n")
    (tmp_path / "main.gpr").write_bytes(b"project Main is end Main;\n")
    names = ["main.c", "main.gpr"]
    original = identities.example_bytes(tmp_path, example, names)
    if change == "name":
        (tmp_path / "main.c").rename(tmp_path / "other.c")
        names[0] = "other.c"
    elif change == "bytes":
        (tmp_path / "main.c").write_bytes(b"int main(void) {return 1;}\n")
    elif change == "settings":
        example.compiler_switches = ["-gnat2022"]
    else:
        (tmp_path / "main.gpr").write_bytes(b"project Other is end Other;\n")
    assert (
        hashlib.md5(identities.example_bytes(tmp_path, example, names)).digest()
        != hashlib.md5(original).digest()
    )


def test_locations_and_state_are_excluded(tmp_path):
    first, second = tmp_path / "one", tmp_path / "two"
    first.mkdir()
    second.mkdir()
    for root in [first, second]:
        (root / "main.c").write_bytes(b"same exact contents\n")
    example = block(
        first / "lesson.rst",
        classes=["c-run", "nosyntax-check"],
        buttons=["run", "compile"],
    )
    other = copy.deepcopy(example)
    other.rst_file = str(second / "different.rst")
    other.project = "Different.Location"
    other.line_start += 30
    other.line_end += 30
    other.active = False
    other.extraction = {"key": "private provenance"}
    other.text_hash = other.text_hash_short = "irrelevant local hashes"
    other.accumulated_text_hash = other.accumulated_text_hash_short = "irrelevant accumulated hashes"
    other.classes.reverse()
    other.buttons.reverse()
    assert identities.example_bytes(
        first, example, ["main.c"]
    ) == identities.example_bytes(second, other, ["main.c"])


@pytest.mark.parametrize(
    "name", ["/absolute.c", "../outside.c", "./main.c", "sub/../main.c", ""]
)
def test_noncanonical_names_are_rejected(tmp_path, name):
    with pytest.raises(ValueError, match="relative"):
        identities.example_bytes(tmp_path, block(tmp_path / "lesson.rst"), [name])


def test_escaping_symlinks_are_rejected(tmp_path):
    root = tmp_path / "example"
    root.mkdir()
    (tmp_path / "outside.c").write_text("outside")
    (root / "main.c").symlink_to(tmp_path / "outside.c")
    with pytest.raises(ValueError, match="relative"):
        identities.example_bytes(root, block(tmp_path / "lesson.rst"), ["main.c"])


def test_dependencies_get_distinct_md5_directories_and_lookup(tmp_path, monkeypatch):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(context_source())
    assert extract(source, build, monkeypatch) is False
    clients = [(p, b) for p, b in records(build) if b.run_it]
    assert len(clients) == 2
    assert clients[0][1].text == clients[1][1].text
    assert clients[0][1].text_hash == clients[1][1].text_hash
    assert clients[0][1].text_hash_short == clients[1][1].text_hash_short
    assert clients[0][1].accumulated_text_hash != clients[1][1].accumulated_text_hash
    assert clients[0][1].accumulated_text_hash_short != clients[1][1].accumulated_text_hash_short
    for path, saved in clients:
        encoded = identities.example_bytes(
            path.parent, saved,
            [entry.name for entry in path.parent.iterdir()
             if entry.is_file() and entry.name != path.name],
        )
        assert saved.text_hash == hashlib.sha512(saved.text.encode()).hexdigest()
        assert saved.text_hash_short == hashlib.md5(saved.text.encode()).hexdigest()
        assert saved.accumulated_text_hash == hashlib.sha512(encoded).hexdigest()
        assert saved.accumulated_text_hash_short == hashlib.md5(encoded).hexdigest()
        assert path.parent.name == saved.accumulated_text_hash_short
        assert len(path.parent.name) == 32
        assert "occurrence_id" not in json.loads(path.read_text())
        assert "source_index" not in json.loads(path.read_text())
        body_digest = hashlib.sha512(saved.text.encode()).hexdigest()
        assert (
            identities.find_block_directory(
                build,
                saved.project,
                str(source),
                saved.line_start + 1,
                None,
                text_hash=body_digest,
            )
            == path.parent
        )
        assert (
            identities.find_block_directory(
                build,
                saved.project,
                str(source),
                saved.line_start + 1,
                hashlib.md5(saved.text.encode()).hexdigest(),
                text_hash=body_digest,
            )
            is None
        )
    assert b"1" in (clients[0][0].parent / "values.h").read_bytes()
    assert b"2" in (clients[1][0].parent / "values.h").read_bytes()


@pytest.mark.parametrize("separate_documents", [False, True])
def test_duplicates_fail_and_preserve_the_first_example(
    tmp_path, monkeypatch, capsys, separate_documents
):
    source, build = tmp_path / "first.rst", tmp_path / "build"
    other = tmp_path / "second.rst"
    body = section(simple_program())
    source.write_text(body if separate_documents else body + body)
    if separate_documents:
        assert extract(source, build, monkeypatch) is False
        path, saved = records(build)[0]
        before = {p.name: p.read_bytes() for p in path.parent.iterdir() if p.is_file()}
        other.write_text(body)
        assert extract(other, build, monkeypatch) is True
        assert {
            p.name: p.read_bytes() for p in path.parent.iterdir() if p.is_file()
        } == before
    else:
        assert extract(source, build, monkeypatch) is True
        assert len(records(build)) == 1
    message = capsys.readouterr().out
    assert "Duplicate complete example" in message
    assert str(source) + ":" in message
    assert str(other if separate_documents else source) + ":" in message
    if not separate_documents:
        parsed = [
            b
            for b in blocks.Block.get_blocks_from_rst(str(source), source.read_text())
            if isinstance(b, blocks.CodeBlock)
        ]
        assert all(str(b.line_start) in message for b in parsed)


def test_distinct_projects_can_contain_the_same_complete_example(tmp_path, monkeypatch):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(
        section(simple_program(), project="One")
        + section(simple_program(), project="Two")
    )
    assert extract(source, build, monkeypatch) is False
    saved = records(build)
    assert len(saved) == 2
    assert saved[0][0].parent.name == saved[1][0].parent.name
    assert saved[0][0].parent.parent != saved[1][0].parent.parent


def test_reprocessing_and_prose_shifts_keep_evidence(tmp_path, monkeypatch):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(section(simple_program()))
    assert extract(source, build, monkeypatch) is False
    path, original = records(build)[0]
    evidence = path.parent / "run.log"
    evidence.write_text("previous checking evidence\n")
    for prefix in ["", "Introductory prose.\n\n"]:
        source.write_text(prefix + section(simple_program()))
        assert extract(source, build, monkeypatch) is False
        current_path, current = records(build)[0]
        assert current_path == path
        assert current.accumulated_text_hash_short == original.accumulated_text_hash_short
        assert evidence.read_text() == "previous checking evidence\n"
        stored = Inventory(build).sources[str(source)]["records"][
            path.relative_to(build).as_posix()
        ]
        assert "source_index" not in stored
        assert "source_index" not in json.loads(path.read_text())


@pytest.mark.parametrize("damage", ["missing", "contents", "extra", "metadata"])
def test_damage_is_repaired_and_evidence_removed(tmp_path, monkeypatch, damage):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(section(simple_program()))
    assert extract(source, build, monkeypatch) is False
    path, saved = records(build)[0]
    expected = (path.parent / "main.c").read_bytes()
    (path.parent / "run.log").write_text("old result")
    if damage == "missing":
        (path.parent / "main.c").unlink()
    elif damage == "contents":
        (path.parent / "main.c").write_bytes(b"broken")
    elif damage == "extra":
        (path.parent / "extra.c").write_text("unexpected input")
    else:
        path.write_text("{")
    assert extract(source, build, monkeypatch) is False
    assert (path.parent / "main.c").read_bytes() == expected
    assert not (path.parent / "run.log").exists()
    assert not (path.parent / "extra.c").exists()


@pytest.mark.parametrize("damage, reason", [
    ("missing-dependency", "values.h"),
    ("wrong-strong-hash", "recalculated accumulated_text_hash"),
    ("wrong-directory-name", "accumulated_text_hash_short"),
    ("missing-metadata", "block_info.json"),
    ("invalid-metadata", "JSON object"),
    ("missing-source-name", "source document and project"),
])
def test_unverified_example_warns_and_is_preserved_without_inventory_adoption(
    tmp_path, monkeypatch, capsys, damage, reason
):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(context_source(values=(1,)))
    assert extract(source, build, monkeypatch) is False
    path, original = next((p, b) for p, b in records(build) if b.run_it)
    orphan = path.parent.parent / ("a" * 32)
    assert not orphan.exists()
    shutil.copytree(path.parent, orphan)
    metadata = orphan / "block_info.json"
    data = json.loads(metadata.read_text())
    data["accumulated_text_hash_short"] = orphan.name
    if damage == "missing-dependency":
        assert "values.h" in data["effective_sources"]
        (orphan / "values.h").unlink()
    elif damage == "wrong-strong-hash":
        data["accumulated_text_hash"] = "0" * 128
        assert data["accumulated_text_hash"] != original.accumulated_text_hash
    elif damage == "wrong-directory-name":
        data["accumulated_text_hash_short"] = path.parent.name
    elif damage == "invalid-metadata":
        data = []
    elif damage == "missing-source-name":
        del data["rst_file"]
    metadata.write_text(json.dumps(data))
    if damage == "missing-metadata":
        metadata.unlink()
    before = {p.relative_to(orphan): p.read_bytes() for p in orphan.rglob("*") if p.is_file()}

    capsys.readouterr()
    assert extract(source, build, monkeypatch) is False
    warnings = [line for line in capsys.readouterr().out.splitlines()
                if "Project cleanup skipped the example directory" in line]
    assert len(warnings) == 1, warnings
    assert "WARNING" in warnings[0] and str(orphan) in warnings[0] and reason in warnings[0]
    assert {p.relative_to(orphan): p.read_bytes() for p in orphan.rglob("*") if p.is_file()} == before
    entry = Inventory(build).sources[str(source)]
    reference = metadata.relative_to(build).as_posix()
    assert reference not in entry["records"]
    assert reference not in entry.get("retained_records", {})


def test_missing_owned_metadata_is_reported_by_inventory_cleanup(tmp_path, monkeypatch, capsys):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(section(simple_program()))
    assert extract(source, build, monkeypatch) is False
    metadata, _ = records(build)[0]
    saved_code = metadata.parent / "main.c"
    before = saved_code.read_bytes()
    metadata.unlink()
    source.write_text(section(simple_program().replace("return 0", "return 1")))
    capsys.readouterr()

    with pytest.raises(ValueError, match="Obsolete owned record is unavailable") as error:
        extract(source, build, monkeypatch)

    assert str(metadata) in str(error.value)
    assert "Project cleanup skipped the example directory" not in capsys.readouterr().out
    assert saved_code.read_bytes() == before
    entry = Inventory(build).sources[str(source)]
    assert entry["complete"] is False
    assert metadata.relative_to(build).as_posix() in entry["retained_records"]


def test_cleanup_stays_quiet_for_other_documents_and_subprojects(tmp_path, monkeypatch, capsys):
    source, other = tmp_path / "lesson.rst", tmp_path / "other.rst"
    build = tmp_path / "build"
    source.write_text(context_source(values=(1,)))
    other.write_text(context_source(values=(2,)) +
                     section(simple_program(), project="Example." + "b" * 32))
    assert extract(other, build, monkeypatch) is False
    saved = {path: path.read_bytes() for path, _ in records(build)}
    assert len(saved) == 3

    capsys.readouterr()
    assert extract(source, build, monkeypatch) is False
    assert "Project cleanup skipped the example directory" not in capsys.readouterr().out
    assert all(path.read_bytes() == contents for path, contents in saved.items())


@pytest.mark.parametrize("change", ["same-document", "other-document", "saved-file"])
def test_forced_md5_collision_preserves_existing_files_and_catalog_ownership(
    tmp_path, monkeypatch, capsys, change
):
    from types import SimpleNamespace

    public = "e" * 32
    monkeypatch.setattr(
        extract_projects,
        "hashlib",
        SimpleNamespace(
            md5=lambda data: SimpleNamespace(hexdigest=lambda: public),
            sha512=hashlib.sha512,
        ),
    )
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(section(simple_program()))
    assert extract(source, build, monkeypatch) is False
    path, _ = records(build)[0]
    changed = tmp_path / "other.rst" if change == "other-document" else source
    if change == "saved-file":
        # The catalog and block metadata still match the incoming document.
        (path.parent / "main.c").write_text("int main(void) { return 7; }\n")
    else:
        changed.write_text(section(simple_program().replace("return 0", "return 1")))
    original = {p.name: p.read_bytes() for p in path.parent.iterdir() if p.is_file()}
    assert extract(changed, build, monkeypatch) is True
    assert "MD5 collision" in capsys.readouterr().out
    assert {
        p.name: p.read_bytes() for p in path.parent.iterdir() if p.is_file()
    } == original
    entry = Inventory(build).sources[str(source)]
    reference = path.relative_to(build).as_posix()
    if change == "other-document":
        assert reference in entry["records"]
    else:
        assert reference in entry["retained_records"]
        assert entry["complete"] is False


@pytest.mark.parametrize("filename", ["main.c", "main.gpr", "main.adc", "main_spark.gpr", "main_spark.adc"])
def test_unreadable_foreign_example_reports_why_it_cannot_be_compared(
    tmp_path, monkeypatch, capsys, filename
):
    source, other = tmp_path / "lesson.rst", tmp_path / "other.rst"
    build = tmp_path / "build"
    example = section(simple_program())
    if filename.startswith("main_spark"):
        example = section(
            "!main.adb\nprocedure Main is begin null; end Main;",
            language="ada", main="main.adb", button="prove_button manual_chop",
        )
    source.write_text(example)
    other.write_text("Another lesson.\n\n" + example)
    assert extract(source, build, monkeypatch) is False
    path, saved = records(build)[0]
    missing = path.parent / filename
    missing.unlink()
    before = {p.name: p.read_bytes() for p in path.parent.iterdir() if p.is_file()}

    assert extract(other, build, monkeypatch) is True
    output = capsys.readouterr().out
    diagnostic = next(line for line in output.splitlines() if "Cannot compare" in line)
    assert f"{source}:{saved.line_start} with {other}:{saved.line_start + 2} " in diagnostic
    assert str(missing) in diagnostic
    assert "MD5 collision" not in output and "Duplicate complete example" not in output
    assert {p.name: p.read_bytes() for p in path.parent.iterdir() if p.is_file()} == before
    reference = path.relative_to(build).as_posix()
    assert reference in Inventory(build).sources[str(source)]["records"]


def test_damaged_metadata_cannot_erase_a_foreign_catalog_record(
    tmp_path, monkeypatch, capsys
):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(section(simple_program()))
    assert extract(source, build, monkeypatch) is False
    path, saved = records(build)[0]
    path.write_text("{")
    (path.parent / "run.log").write_text("foreign evidence")
    before = {p.name: p.read_bytes() for p in path.parent.iterdir() if p.is_file()}
    other = tmp_path / "other.rst"
    other.write_text(source.read_text())
    assert extract(other, build, monkeypatch) is True
    assert "belongs to" in capsys.readouterr().out
    assert {
        p.name: p.read_bytes() for p in path.parent.iterdir() if p.is_file()
    } == before


def test_failed_predecessor_reconciles_absent_md5s_after_prose_shift(
    tmp_path, monkeypatch
):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(context_source(values=(1,)))
    assert extract(source, build, monkeypatch) is False
    original = records(build)
    source.write_text(
        "New prose.\n\n"
        + context_source(values=(1,)).replace("!values.h", "not a filename marker")
    )
    assert extract(source, build, monkeypatch) is True
    assert all(not p.exists() for p, _ in original)
    current = records(build)
    assert len(current) == 1
    assert "values.h" not in current[0][1].effective_sources


def test_nested_filenames_and_missing_file_failures(tmp_path):
    (tmp_path / "include").mkdir()
    (tmp_path / "include" / "value.h").write_bytes(b"complete")
    example = block(tmp_path / "lesson.rst")
    assert b"include/value.h" in identities.example_bytes(
        tmp_path, example, ["include/value.h"]
    )
    with pytest.raises(OSError):
        identities.example_bytes(tmp_path, example, ["missing.c"])


def test_targeted_dependency_edit_replaces_only_selected_old_directory(
    tmp_path, monkeypatch
):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(context_source())
    assert extract(source, build, monkeypatch) is False
    old_records = records(build)
    old_path, old = [entry for entry in old_records if entry[1].run_it][1]
    retained = {p: p.read_bytes() for p, b in old_records
                if p != old_path and "VALUE 2" not in b.text}
    source.write_text(source.read_text().replace("VALUE 2", "VALUE 3"))
    monkeypatch.setattr(extract_projects, "code_block_at", old.line_start + 1)
    assert extract(source, build, monkeypatch) is False
    assert not old_path.parent.exists()
    path, new = next(
        (p, b) for p, b in records(build) if b.run_it and b.line_start == old.line_start
    )
    assert path.parent.name == new.accumulated_text_hash_short != old.accumulated_text_hash_short
    assert (
        identities.find_block_directory(
            build,
            new.project,
            str(source),
            new.line_start + 1,
            None,
            text_hash=hashlib.sha512(new.text.encode()).hexdigest(),
        )
        == path.parent
    )
    assert {p: p.read_bytes() for p in retained} == retained


def test_project_alias_cannot_overwrite_another_project_at_the_same_path(
    tmp_path, monkeypatch, capsys
):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(section(simple_program(), project="A.B"))
    assert extract(source, build, monkeypatch) is False
    path, saved = records(build)[0]
    original = {p.name: p.read_bytes() for p in path.parent.iterdir() if p.is_file()}
    source.write_text(source.read_text() + section(simple_program(), project="A/B"))
    parsed = [
        b
        for b in blocks.Block.get_blocks_from_rst(str(source), source.read_text())
        if isinstance(b, blocks.CodeBlock)
    ]
    monkeypatch.setattr(extract_projects, "code_block_at", parsed[1].line_start + 1)
    assert extract(source, build, monkeypatch) is True
    assert "Duplicate complete example" in capsys.readouterr().out
    assert {
        p.name: p.read_bytes() for p in path.parent.iterdir() if p.is_file()
    } == original


def test_inserting_a_block_does_not_reassign_unselected_output(tmp_path, monkeypatch):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    first = section(simple_program())
    second = section(simple_program().replace("return 0", "return 1"))
    source.write_text(first + second)
    assert extract(source, build, monkeypatch) is False
    before = {}
    for path, saved in records(build):
        (path.parent / "run.log").write_text(f"checked {saved.accumulated_text_hash_short}\n")
        before[path] = {
            item.name: item.read_bytes() for item in path.parent.iterdir()
            if item.is_file() and item.name != "block_info.json"
        }
    inserted = section(simple_program().replace("return 0", "return 2"))
    source.write_text(inserted + first + second)
    parsed = [
        b
        for b in blocks.Block.get_blocks_from_rst(str(source), source.read_text())
        if isinstance(b, blocks.CodeBlock)
    ]
    monkeypatch.setattr(extract_projects, "code_block_at", parsed[1].line_start + 1)
    assert extract(source, build, monkeypatch) is False
    unselected_path = next(
        p for p in before if b"return 1" in (p.parent / "main.c").read_bytes()
    )
    assert {item.name: item.read_bytes() for item in unselected_path.parent.iterdir()
            if item.is_file() and item.name != "block_info.json"} == before[unselected_path]
    assert len(records(build)) == 2


@pytest.mark.parametrize("generated", ["MAIN_GPR", "COMMON_ADC"])
def test_generated_configuration_enters_the_extraction_reference(
    tmp_path, monkeypatch, generated
):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(section(simple_program(), button="compile_button"))
    assert extract(source, build, monkeypatch) is False
    path, before = records(build)[0]
    monkeypatch.setattr(
        extract_projects,
        generated,
        getattr(extract_projects, generated) + "\n-- changed generated input\n",
    )
    assert extract(source, build, monkeypatch) is False
    current_path, current = records(build)[0]
    assert current.text == before.text
    assert current.accumulated_text_hash_short != before.accumulated_text_hash_short
    assert current_path != path
    assert not path.exists()


@pytest.mark.parametrize("collision", [False, True])
def test_concurrent_extractors_cannot_share_or_overwrite_a_destination(
    tmp_path, collision
):
    from .catalog_process_helpers import WORKERS, child, event, finished, release

    source, other, build = (
        tmp_path / "first.rst",
        tmp_path / "second.rst",
        tmp_path / "build",
    )
    build.mkdir()
    source.write_text(section(simple_program()))
    other.write_text(
        section(
            simple_program().replace("return 0", "return 1")
            if collision
            else simple_program()
        )
    )
    options = ["force-collision"] if collision else []
    worker = WORKERS / "competing_extract.py"
    with child(worker, source, build, *options) as first:
        assert event(first) == {"event": "attempt"}
        release(first, "acquire")
        assert event(first) == {"event": "entered"}
        with child(worker, other, build, *options) as second:
            assert event(second) == {"event": "attempt"}
            release(second, "acquire")
            assert event(second) == {"event": "blocked"}
            release(first, "extract")
            assert event(first)["failed"] is False
            finished(first)
            assert event(second) == {"event": "entered"}
            original = {
                p: p.read_bytes()
                for p in build.rglob("*")
                if p.is_file()
                and "latest" not in p.parts
                and ".rst_pipeline" not in p.parts
            }
            release(second, "extract")
            result = event(second)
            assert result["failed"] is True
            assert (
                "MD5 collision" if collision else "Duplicate complete example"
            ) in result["diagnostics"]
            finished(second)
            assert {p: p.read_bytes() for p in original} == original
    saved = records(build)
    assert len(saved) == 1 and saved[0][1].rst_file == str(source)
    assert b"return 0" in (saved[0][0].parent / "main.c").read_bytes()


def test_failed_cache_publication_does_not_reserve_a_public_reference(
    tmp_path, monkeypatch, capsys
):
    from rst_code_example_pipeline import extraction_cache

    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(section(simple_program()) * 2)
    original = extraction_cache.SourceCache.publish
    calls = []

    def publish(cache, contribution):
        calls.append(contribution)
        if len(calls) == 1:
            raise RuntimeError("publication interrupted")
        original(cache, contribution)

    monkeypatch.setattr(extraction_cache.SourceCache, "publish", publish)
    assert extract(source, build, monkeypatch) is True
    saved = records(build)
    assert len(saved) == 1
    parsed = [
        b
        for b in blocks.Block.get_blocks_from_rst(str(source), source.read_text())
        if isinstance(b, blocks.CodeBlock)
    ]
    assert saved[0][1].line_start == parsed[1].line_start
    diagnostics = capsys.readouterr().out
    assert "publication interrupted" in diagnostics
    assert "Duplicate complete example" not in diagnostics


@pytest.mark.parametrize("retained", [False, True])
@pytest.mark.parametrize("invalid", [0, True, -1, None, "0"])
def test_removed_position_field_is_rejected_in_current_and_retained_rows(
    tmp_path, monkeypatch, retained, invalid
):
    from rst_code_example_pipeline.inventory import validate_sources

    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(section(simple_program()))
    assert extract(source, build, monkeypatch) is False
    store = Inventory(build)
    if retained:
        store.invalidate_source(str(source))
    saved = copy.deepcopy(store.sources)
    row = next(
        iter(saved[str(source)]["retained_records" if retained else "records"].values())
    )
    row["source_index"] = invalid
    with pytest.raises(ValueError):
        validate_sources(saved)


# ---------------------------------------------------------------------------
# Selected extraction validates later examples without publishing their files
# ---------------------------------------------------------------------------

@pytest.mark.parametrize("warm", [False, True])
def test_selected_first_duplicate_reports_both_blocks_without_overwriting_later_output(
    tmp_path, warm
):
    from .identity_helpers import extract_command

    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    first = section(simple_program())
    later = section(simple_program().replace("return 0", "return 1"))
    preserved = {}
    if warm:
        source.write_text(first + later)
        initial = extract_command(source, build)
        assert initial.returncode == 0, initial.stdout + initial.stderr
        later_path, _ = records(build)[1]
        (later_path.parent / "run.log").write_text("Earlier checking output\n")
        preserved = {
            p: p.read_bytes()
            for p in build.rglob("*")
            if p.is_file()
            and ".rst_pipeline" not in p.parts
            and "latest" not in p.parts
        }
    source.write_text(later + later)
    parsed = [
        b
        for b in blocks.Block.get_blocks_from_rst(str(source), source.read_text())
        if isinstance(b, blocks.CodeBlock)
    ]
    selected = extract_command(source, build, line=parsed[0].line_start + 1)
    diagnostics = selected.stdout + selected.stderr
    assert selected.returncode != 0, diagnostics
    assert "Duplicate complete example" in diagnostics
    assert all(f"{source}:{b.line_start}" in diagnostics for b in parsed)
    assert {p: p.read_bytes() for p in preserved} == preserved
    if not warm:
        assert records(build) == []


@pytest.mark.parametrize("warm", [False, True])
def test_later_malformed_unselected_block_rejects_update_and_preserves_project(
    tmp_path, monkeypatch, warm
):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(section(simple_program()))
    if warm:
        assert extract(source, build, monkeypatch) is False
        path, _ = records(build)[0]
        (path.parent / "run.log").write_text("previous checking output")
    preserved = {
        p: p.read_bytes() for p in build.rglob("*")
        if p.is_file() and ".rst_pipeline" not in p.parts
    }
    source.write_text(section(simple_program().replace("return 0", "return 2"))
        + section("Not a filename marker or complete source", classes="c-nocheck"))
    selected = next(b for b in blocks.Block.get_blocks_from_rst(str(source), source.read_text())
        if isinstance(b, blocks.CodeBlock))
    monkeypatch.setattr(extract_projects, "code_block_at", selected.line_start + 1)
    assert extract(source, build, monkeypatch) is True
    assert {p: p.read_bytes() for p in preserved} == preserved
    assert len(records(build)) == (1 if warm else 0)


def test_later_identical_client_with_different_dependencies_is_valid_when_first_selected(
    tmp_path, monkeypatch
):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(context_source())
    parsed = [
        b
        for b in blocks.Block.get_blocks_from_rst(str(source), source.read_text())
        if isinstance(b, blocks.CodeBlock)
    ]
    assert parsed[1].text == parsed[3].text
    monkeypatch.setattr(extract_projects, "code_block_at", parsed[1].line_start + 1)
    assert extract(source, build, monkeypatch) is False
    saved = records(build)
    assert len(saved) == 1
    assert saved[0][1].line_start == parsed[1].line_start
    assert b"VALUE 1" in (saved[0][0].parent / "values.h").read_bytes()
    latest = saved[0][0].parent.parent / "latest" / "values.h"
    assert b"VALUE 1" in latest.read_bytes()


def test_selected_md5_collision_with_a_later_block_preserves_saved_example(
    tmp_path, monkeypatch, capsys
):
    from types import SimpleNamespace

    public = "e" * 32
    monkeypatch.setattr(
        extract_projects,
        "hashlib",
        SimpleNamespace(
            md5=lambda data: SimpleNamespace(hexdigest=lambda: public),
            sha512=hashlib.sha512,
        ),
    )
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    first = section(simple_program())
    source.write_text(first)
    assert extract(source, build, monkeypatch) is False
    path, _ = records(build)[0]
    (path.parent / "run.log").write_text("Earlier checking output\n")
    preserved = {p: p.read_bytes() for p in path.parent.iterdir() if p.is_file()}
    source.write_text(first + section(simple_program().replace("return 0", "return 1")))
    parsed = [
        b
        for b in blocks.Block.get_blocks_from_rst(str(source), source.read_text())
        if isinstance(b, blocks.CodeBlock)
    ]
    monkeypatch.setattr(extract_projects, "code_block_at", parsed[0].line_start + 1)
    assert extract(source, build, monkeypatch) is True
    diagnostics = capsys.readouterr().out
    assert "MD5 collision" in diagnostics
    assert all(f"{source}:{b.line_start}" in diagnostics for b in parsed)
    assert {p: p.read_bytes() for p in preserved} == preserved


def test_unselected_later_duplicates_reject_the_selected_project(tmp_path, monkeypatch, capsys):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    later = section(simple_program().replace("return 0", "return 1"))
    source.write_text(section(simple_program()) + later + later)
    selected = next(b for b in blocks.Block.get_blocks_from_rst(str(source), source.read_text())
        if isinstance(b, blocks.CodeBlock))
    monkeypatch.setattr(extract_projects, "code_block_at", selected.line_start + 1)
    assert extract(source, build, monkeypatch) is True
    assert records(build) == []
    assert "Duplicate complete example" in capsys.readouterr().out


# ---------------------------------------------------------------------------
# Removed positional identities stay absent across selection refreshes
# ---------------------------------------------------------------------------

def test_custom_selection_and_retained_state_omit_removed_identity_fields(
    tmp_path, monkeypatch
):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    selection = build / "custom-selection.json"
    source.write_text(section(simple_program()))
    build.mkdir()
    monkeypatch.chdir(build)
    assert extract_projects.analyze_file(str(source), str(selection)) is False
    path, _ = records(build)[0]
    reference = path.relative_to(build).as_posix()
    store = Inventory(build)
    private = store.sources[str(source)]["records"][reference]
    assert "source_index" not in private
    for refresh in [False, True]:
        if refresh:
            selected = extract_projects.ProjectsList.from_json_file(str(selection))
            assert selected is not None
            selected.refresh_inventory(str(build))
            selected.to_json_file(str(selection))
        exported = json.loads(selection.read_text())
        row = exported["sources"][str(source)]["records"][reference]
        assert "source_index" not in row
        assert "source_index" not in row["block"]
        assert "occurrence_id" not in row["block"]
        assert "source_index" not in json.loads(path.read_text())
        direct = store.selected_sources({str(source): [reference]})
        assert "source_index" not in direct[str(source)]["records"][reference]
        assert "occurrence_id" not in direct[str(source)]["records"][reference]["block"]
        assert "source_index" not in private
        assert "source_index" not in Inventory(build).sources[str(source)]["records"][reference]
        inventory_export = json.loads(store.path.read_text())
        assert "source_index" not in inventory_export["sources"][str(source)]["records"][reference]


# ---------------------------------------------------------------------------
# Refreshing previously published current examples preserves readable evidence
# ---------------------------------------------------------------------------

@pytest.mark.parametrize("failure", [None, "read", "decode", "directory", "write", "corrupt-metadata", "changed-input"])
def test_refresh_of_current_unselected_metadata_handles_io_failures(
    tmp_path, monkeypatch, failure
):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    source.write_text(section(simple_program(), button="no_button", classes="c-nocheck"))
    assert extract(source, build, monkeypatch) is False
    path, saved = records(build)[0]
    (path.parent / "run.log").write_text("existing checked output")
    before = {p.name: p.read_bytes() for p in path.parent.iterdir() if p.is_file()}
    prepared = copy.deepcopy(saved)
    prepared.active = False
    prepared.line_start += 20
    prepared.line_end += 20
    encoded = identities.example_bytes(path.parent, saved, list(saved.effective_sources))
    examples = {saved.accumulated_text_hash_short: (prepared, encoded)}
    if failure == "corrupt-metadata":
        path.write_text("{")
        before["block_info.json"] = path.read_bytes()
    elif failure == "changed-input":
        (path.parent / "main.c").write_text("int main(void) { return 99; }\n")
        before["main.c"] = (path.parent / "main.c").read_bytes()
    if failure in {"read", "decode"}:
        def cannot_read(_name):
            raise PermissionError("metadata cannot be read") if failure == "read" else ValueError("metadata cannot be decoded")
        monkeypatch.setattr(blocks.CodeBlock, "from_json_file", staticmethod(cannot_read))
    elif failure == "directory":
        original = type(path).iterdir
        def cannot_list(directory):
            if directory == path.parent:
                raise PermissionError("directory cannot be listed")
            return original(directory)
        monkeypatch.setattr(type(path), "iterdir", cannot_list)
    elif failure == "write":
        def cannot_write(_self, _name):
            raise PermissionError("metadata cannot be written")
        monkeypatch.setattr(blocks.CodeBlock, "to_json_file", cannot_write)
    if failure == "write":
        with pytest.raises(PermissionError, match="cannot be written"):
            extract_projects._refresh_unselected(path.parent.parent, examples)
    else:
        refreshed = extract_projects._refresh_unselected(path.parent.parent, examples)
        assert refreshed == ([path] if failure is None else [])
    current = {name: (path.parent / name).read_bytes() for name in before}
    if failure is None:
        metadata = json.loads(current.pop("block_info.json"))
        assert metadata["line_start"] == prepared.line_start
        assert metadata["active"] == saved.active
        before.pop("block_info.json")
    assert current == before
