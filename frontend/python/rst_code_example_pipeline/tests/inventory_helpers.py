"""Materialized inventory fixtures and observations independent of identity code."""

import hashlib
import json
from pathlib import Path

from rst_code_example_pipeline import blocks, constants, extract_projects, identities, inventory

from .identity_helpers import LESSON_NAME, PROJECT_NAME, printed_program, section
from .process_helpers import run_process

FIXTURES = Path(__file__).parent / "fixtures" / "inventory"
SCHEMA_REFERENCE = "projects/Example/fixture/block_info.json"
INVENTORY_MESSAGE = "inventory example"
BUILD_NAME = "build"
SOURCE_NAME = "main.c"
PROJECT_FILENAME = "example.gpr"
PRAGMA_FILENAME = "gnat.adc"


def sha(data):
    return hashlib.sha512(data).hexdigest()


def schema_sources(source):
    """Load a fixed valid v1 payload, substituting only its absolute owner path."""
    text = (FIXTURES / "inventory-v1.json").read_text()
    return json.loads(text.replace('"__SOURCE__"', json.dumps(str(source))))["sources"]


def write_record(root, source, project=PROJECT_NAME, ordinal=0, legacy=False):
    source_text = (FIXTURES / SOURCE_NAME).read_text()
    block = blocks.CodeBlock(
        rst_file=str(source),
        line_start=4 + ordinal * 10,
        line_end=10 + ordinal * 10,
        text=f"!{SOURCE_NAME}\n" + source_text,
        language="c",
        project=project,
        main_file=SOURCE_NAME,
        gnat_version=[],
        gnatprove_version=[],
        gprbuild_version=[],
        compiler_switches=[],
        classes=[],
        manual_chop=True,
        buttons=["run"],
        source_files=[SOURCE_NAME],
        project_filename=PROJECT_FILENAME,
        project_main_file=SOURCE_NAME,
        effective_sources={SOURCE_NAME: sha(source_text.encode())},
        extraction={"key": "a" * 128, "inputs": {"example": "provenance"}},
        accumulated_text_hash_short="a" * 32,
    )
    directory = root / extract_projects.get_project_dir(project) / f"fixture-{ordinal}"
    directory.mkdir(parents=True, exist_ok=True)

    for name in (SOURCE_NAME, PROJECT_FILENAME, PRAGMA_FILENAME):
        (directory / name).write_bytes((FIXTURES / name).read_bytes())

    path = directory / constants.BLOCK_INFO_FILENAME
    if legacy:
        value = json.loads((FIXTURES / "legacy-block.json").read_text())
        value.update(
            rst_file=str(source),
            project=project,
            line_start=block.line_start,
            line_end=block.line_end,
            accumulated_text_hash_short=block.accumulated_text_hash_short,
            accumulated_text_hash="a" * 128,
        )
        path.write_text(json.dumps(value, indent=4))
        block = blocks.CodeBlock.from_json_file(str(path))
        assert block is not None
    else:
        block.to_json_file(str(path))

    block.accumulated_text_hash = hashlib.sha512(identities.example_bytes(
        directory, block, [SOURCE_NAME, PROJECT_FILENAME, PRAGMA_FILENAME]
    )).hexdigest()
    block.to_json_file(str(path))

    return path.relative_to(root).as_posix(), path, block


def stored(tmp_path, legacy=False):
    root, source = tmp_path / BUILD_NAME, tmp_path / LESSON_NAME
    source.write_bytes(b"Original source bytes\r\n")
    reference, path, block = write_record(root, source, legacy=legacy)
    store = inventory.Inventory(root)
    store.replace_source(
        str(source), sha(source.read_bytes()), [reference], complete=True
    )
    return store, source, reference, path, block


def program(project=PROJECT_NAME, language="c", result=0):
    if language == "ada":
        template = (FIXTURES / "print-result.adb.in").read_text()
        failure = "   raise Program_Error;\n" if result else ""
        body = template.replace("@FAILURE@", failure)
        return section(body, language, project, main="main.adb")

    return section(printed_program(INVENTORY_MESSAGE, status=result), project=project)


def run(command, *arguments, cwd):
    return run_process([command, *map(str, arguments)], cwd=cwd)


def extract_cli(source, build, selection=None, *extra):
    options = ["--build-dir", build]
    if selection is not None:
        options += ["--extracted_projects", selection]

    result = run("extract-code", *options, *extra, source, cwd=source.parent)
    assert result.returncode == 0, result.stdout + result.stderr
    return result


def records(build, source=None):
    found = []
    for path in (build / "projects").rglob(constants.BLOCK_INFO_FILENAME):
        block = blocks.CodeBlock.from_json_file(str(path))
        assert block is not None
        if source is None or block.rst_file == str(source):
            found.append((path, block))

    return sorted(found, key=lambda item: (item[1].rst_file, item[1].line_start))


def all_bytes(directory):
    return {path: path.read_bytes() for path in directory.rglob("*") if path.is_file()}


def entry(build, source):
    return inventory.Inventory(build).sources[str(source)]


def replace_with_legacy_owner(path, block):
    """Write a fixed old block schema with this occurrence's owner coordinates."""
    value = json.loads((FIXTURES / "legacy-block.json").read_text())
    value.update(
        rst_file=block.rst_file,
        project=block.project,
        line_start=block.line_start,
        line_end=block.line_end,
        accumulated_text_hash_short=block.accumulated_text_hash_short,
        accumulated_text_hash=block.accumulated_text_hash,
    )
    path.write_text(json.dumps(value, indent=4))


def retained_sources(source):
    text = (FIXTURES / "retained-inventory-v1.json").read_text()
    return json.loads(text.replace('"__SOURCE__"', json.dumps(str(source))))
