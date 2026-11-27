"""Local block hashes and complete-example hashes describe different inputs."""

import hashlib
import json
from pathlib import Path

import pytest

from rst_code_example_pipeline import blocks, constants, extract_projects
from rst_code_example_pipeline.checks import BlockCheck

from .identity_helpers import block, records, section, simple_program


HASH_FIELDS = (
    "text_hash", "text_hash_short",
    "accumulated_text_hash", "accumulated_text_hash_short",
)


# ---------------------------------------------------------------------------
# Hashes before extraction and their serialized representation
# ---------------------------------------------------------------------------

@pytest.mark.parametrize("text", ["", "same body\r\nwith a NUL\x00", "é = λ\n"])
def test_constructor_hashes_exact_own_text_without_accumulated_inputs(tmp_path, text):
    current = block(tmp_path / "lesson.rst", text=text)

    assert current.text_hash == hashlib.sha512(text.encode("utf-8")).hexdigest()
    assert current.text_hash_short == hashlib.md5(text.encode("utf-8")).hexdigest()
    assert current.accumulated_text_hash is None
    assert current.accumulated_text_hash_short is None


def test_parser_and_legacy_metadata_do_not_invent_complete_example_hashes(tmp_path):
    source = tmp_path / "lesson.rst"
    source.write_text(section(simple_program()))
    parsed = [current for current in blocks.Block.get_blocks_from_rst(
        str(source), source.read_text()) if isinstance(current, blocks.CodeBlock)]

    assert len(parsed) == 1
    current = parsed[0]
    assert current.text_hash == hashlib.sha512(current.text.encode()).hexdigest()
    assert current.text_hash_short == hashlib.md5(current.text.encode()).hexdigest()
    assert current.accumulated_text_hash is None
    assert current.accumulated_text_hash_short is None

    metadata = tmp_path / constants.BLOCK_INFO_FILENAME
    current.to_json_file(str(metadata))
    data = json.loads(metadata.read_text())
    assert data["accumulated_text_hash"] is None
    assert data["accumulated_text_hash_short"] is None
    del data["accumulated_text_hash"], data["accumulated_text_hash_short"]
    metadata.write_text(json.dumps(data))
    restored = blocks.CodeBlock.from_json_file(str(metadata))

    assert restored is not None
    assert restored.text_hash_short == current.text_hash_short
    assert restored.accumulated_text_hash is None
    assert restored.accumulated_text_hash_short is None


def test_metadata_and_check_json_preserve_four_distinct_values(tmp_path):
    values = {name: f"independent-{name}" for name in HASH_FIELDS}
    current = block(tmp_path / "lesson.rst", **values)
    metadata = tmp_path / constants.BLOCK_INFO_FILENAME
    current.to_json_file(str(metadata))
    restored = blocks.CodeBlock.from_json_file(str(metadata))

    assert restored is not None
    for name, value in values.items():
        assert json.loads(metadata.read_text())[name] == value
        assert getattr(restored, name) == value

    check = BlockCheck(
        text_hash=values["text_hash"],
        text_hash_short=values["text_hash_short"],
        accumulated_text_hash=values["accumulated_text_hash"],
        accumulated_text_hash_short=values["accumulated_text_hash_short"],
    )
    result_file = tmp_path / constants.BLOCK_CHECKS_FILENAME
    check.to_json_file(str(result_file))
    result = BlockCheck.from_json_file(str(result_file))

    assert result is not None
    for name, value in values.items():
        assert json.loads(result_file.read_text())[name] == value
        assert getattr(result, name) == value


# ---------------------------------------------------------------------------
# Hashes after complete files and configuration have been prepared
# ---------------------------------------------------------------------------

@pytest.mark.parametrize("change", ["body", "settings", "generated-project"])
def test_extraction_updates_complete_hashes_without_changing_local_hash_meaning(
    tmp_path, monkeypatch, change
):
    source, build = tmp_path / "lesson.rst", tmp_path / "build"
    body = simple_program()
    source.write_text(section(body))
    build.mkdir()
    monkeypatch.chdir(build)
    assert extract_projects.analyze_file(str(source)) is False
    original_path, original = records(build)[0]
    original_reference = original_path.parent.name

    if change == "body":
        assert "return 0" in body
        source.write_text(section(body.replace("return 0", "return 1")))
    elif change == "settings":
        source.write_text(section(body, classes="nosyntax-check"))
    else:
        write_project_file = extract_projects.write_project_file

        def changed_project(*args, **kwargs):
            filename = write_project_file(*args, **kwargs)
            with Path(filename).open("a") as output:
                output.write("\n-- An additional generated configuration comment\n")
            return filename

        monkeypatch.setattr(extract_projects, "write_project_file", changed_project)

    assert extract_projects.analyze_file(str(source)) is False
    path, current = records(build)[0]
    assert path.parent.name == current.accumulated_text_hash_short
    assert current.accumulated_text_hash != original.accumulated_text_hash
    assert current.accumulated_text_hash_short != original.accumulated_text_hash_short
    assert path.parent.name != original_reference
    assert not original_path.parent.exists()
    assert current.text_hash == hashlib.sha512(current.text.encode()).hexdigest()
    assert current.text_hash_short == hashlib.md5(current.text.encode()).hexdigest()

    if change == "body":
        assert current.text_hash != original.text_hash
        assert current.text_hash_short != original.text_hash_short
    else:
        assert current.text == original.text
        assert current.text_hash == original.text_hash
        assert current.text_hash_short == original.text_hash_short
