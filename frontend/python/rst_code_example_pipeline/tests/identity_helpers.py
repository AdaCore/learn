"""Input builders and file observations for source occurrence tests.

Expected identities and ownership remain in the tests. These helpers create
examples and inspect their files without calling identity calculations.
"""

from pathlib import Path
import json
import hashlib
from typing import Any

from rst_code_example_pipeline import blocks, constants, extract_projects, identities
from rst_code_example_pipeline.chop import manual_chop

from .process_helpers import run_process

PROJECT_NAME = "Example"
LESSON_NAME = "lesson.rst"
SELECTION_NAME = "selected.json"
RUN_LOG_NAME = "run.log"
WARM_CHECK_MESSAGE = "already checked"
INTRODUCTION = "New introductory prose.\n\n"
COMMAND_TIMEOUT_SECONDS = 180
FIXTURES = Path(__file__).parent / "fixtures" / "identities"


def simple_program():
    return "!main.c\n" + (FIXTURES / "main.c").read_text()


def printed_program(message, status=0):
    template = (FIXTURES / "print-result.c.in").read_text()
    body = template.replace("@MESSAGE@", message).replace("@STATUS@", str(status))
    return "!main.c\n" + body


def block(source, **changes):
    fields: dict[str, Any] = {
        "rst_file": str(source),
        "line_start": 4,
        "line_end": 10,
        "text": simple_program(),
        "language": "c",
        "project": PROJECT_NAME,
        "main_file": "main.c",
        "gnat_version": [],
        "gnatprove_version": [],
        "gprbuild_version": [],
        "compiler_switches": [],
        "classes": [],
        "manual_chop": True,
        "buttons": ["run"],
    }
    fields.update(changes)
    return blocks.CodeBlock(**fields)


def write_record(directory, code_block):
    directory.mkdir(parents=True, exist_ok=True)
    sources = manual_chop(code_block.text.splitlines())
    for source in sources:
        (directory / source.basename).write_text(source.content)
    if not code_block.source_files:
        code_block.source_files = [source.basename for source in sources]
    code_block.accumulated_text_hash = hashlib.sha512(
        identities.example_bytes(directory, code_block, code_block.source_files)
    ).hexdigest()
    if code_block.accumulated_text_hash_short is None:
        code_block.accumulated_text_hash_short = "a" * 32
    path = directory / constants.BLOCK_INFO_FILENAME
    code_block.to_json_file(str(path))
    return path


def records(build):
    found = []

    for path in build.rglob(constants.BLOCK_INFO_FILENAME):
        code_block = blocks.CodeBlock.from_json_file(str(path))
        assert code_block is not None, path
        found.append((path, code_block))

    return sorted(found, key=lambda entry: (entry[1].rst_file, entry[1].line_start))


def section(
    body,
    language="c",
    project=PROJECT_NAME,
    button="run_button",
    classes="",
    main="main.c",
):
    directive = f".. code:: {language} project={project} main={main} {button}\n"

    if classes:
        directive += f"   :class: {classes}\n"

    indented_body = "\n".join("   " + line for line in body.splitlines())
    return f"{directive}\n{indented_body}\n\nExplanation.\n\n"


def context_source(language="c", values=(1, 2), project=PROJECT_NAME):
    if language == "ada":
        main = "main.adb"
        declaration = (FIXTURES / "values.ads.in").read_text()
        client = (FIXTURES / "main.adb").read_text()
    else:
        main = "main.c"
        declaration = "!values.h\n" + (FIXTURES / "values.h.in").read_text()
        client = "!main.c\n" + (FIXTURES / "client.c").read_text()

    examples = []

    for value in values:
        dependency = declaration.replace("@VALUE@", str(value))
        examples.append(
            section(
                dependency, language, project, "no_button", f"{language}-nocheck", main
            )
        )
        examples.append(section(client, language, project, main=main))

    return "".join(examples)


def extract(source, build, monkeypatch, selection=None, manifest=None):
    build.mkdir(parents=True, exist_ok=True)
    monkeypatch.chdir(build)
    monkeypatch.setattr(extract_projects, "code_block_at", selection)
    manifest_path = str(manifest) if manifest is not None else None

    failed = extract_projects.analyze_file(str(source), manifest_path)

    assert failed is False
    assert Path.cwd() == build
    return records(build)


def clients(build):
    return [
        (path, code_block) for path, code_block in records(build) if code_block.run_it
    ]


def source_bytes(path, code_block):
    assert code_block.effective_sources is not None
    return {
        name: (path.parent / name).read_bytes() for name in code_block.effective_sources
    }


def all_bytes(directory):
    return {
        str(path.relative_to(directory)): path.read_bytes()
        for path in directory.rglob("*")
        if path.is_file()
    }


def run(command, *args, cwd):
    """Run installed commands through the shared owned-process harness."""
    return run_process(
        [command, *map(str, args)],
        cwd=cwd,
        timeout=COMMAND_TIMEOUT_SECONDS,
    )


def extract_command(source, build, *, manifest=None, line=None, cwd=None):
    arguments = ["--build-dir", build]

    if manifest is not None:
        arguments.extend(["--extracted_projects", manifest])
    if line is not None:
        arguments.extend(["--code-block-at", line])

    return run("extract-code", *arguments, source, cwd=cwd or source.parent)


def check_command(*, manifest=None, build=None, verbose=False, cwd):
    arguments = []

    if manifest is not None:
        arguments.extend(["--extracted_projects", manifest])
    if build is not None:
        arguments.extend(["--build-dir", build])
    if verbose:
        arguments.append("--verbose")

    return run("check-code", *arguments, cwd=cwd)


def legacy_record(source):
    data = json.loads((FIXTURES / "legacy-record.json").read_text())
    data["rst_file"] = str(source)
    return data


def relocated_legacy_record(input_block, *, no_check=False):
    """Adapt fixed legacy C input data without copying a serialized record."""
    assert input_block.language == "c"
    data = legacy_record(input_block.rst_file)
    data.update(
        line_start=input_block.line_start,
        line_end=input_block.line_end,
        text=input_block.text,
        project=input_block.project,
        gnat_version=input_block.gnat_version,
        gnatprove_version=input_block.gnatprove_version,
        gprbuild_version=input_block.gprbuild_version,
        text_hash=hashlib.sha512(input_block.text.encode()).hexdigest(),
        text_hash_short=hashlib.md5(input_block.text.encode()).hexdigest(),
    )

    if no_check:
        data.update(
            buttons=["no"],
            classes=["c-nocheck"],
            no_check=True,
            run_it=False,
            compile_it=False,
            project_filename=None,
            project_main_file=None,
        )

    return data


def legacy_prefix_export(source, build, selected_index):
    """Keep genuine checked evidence in the old text-prefix directory layout."""
    parsed = [
        code_block
        for code_block in blocks.Block.get_blocks_from_rst(
            str(source), source.read_text()
        )
        if isinstance(code_block, blocks.CodeBlock)
    ]
    selected = parsed[selected_index]
    extracted = run(
        "extract-code",
        "--build-dir",
        build,
        "--code-block-at",
        selected.line_start + 1,
        source,
        cwd=source.parent,
    )
    assert extracted.returncode == 0, extracted.stdout + extracted.stderr
    path, current = records(build)[0]
    assert (current.line_start, current.line_end) == (
        selected.line_start,
        selected.line_end,
    )

    checked = run("check-block", path, cwd=source.parent)
    assert checked.returncode == 0, checked.stdout + checked.stderr
    prefix = path.parent.parent / current.text_hash_short

    if path.parent != prefix:
        assert not prefix.exists()
        path.parent.rename(prefix)
        path = prefix / constants.BLOCK_INFO_FILENAME

    # Relocate a fixed old-schema fixture. The expected hashes come from the
    # source input, independently of the current serializer and extracted record.
    data = relocated_legacy_record(selected)
    assert current.text_hash == data["text_hash"]
    assert current.text_hash_short == data["text_hash_short"]
    path.write_text(json.dumps(data, indent=4))
    legacy = blocks.CodeBlock.from_json_file(str(path))

    assert legacy is not None
    assert "occurrence_id" not in vars(legacy)
    assert legacy.effective_sources is None
    assert (prefix / RUN_LOG_NAME).is_file()
    return path, legacy, parsed
