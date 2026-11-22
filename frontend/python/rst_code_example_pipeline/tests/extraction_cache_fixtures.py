"""Readable inputs and observations for extraction-cache integration tests."""

from pathlib import Path
from string import Template
from typing import Any

from rst_code_example_pipeline import blocks, constants, extract_projects
from rst_code_example_pipeline.resource import Resource

from .process_helpers import run_process

DATA = Path(__file__).parent / "fixtures" / "extraction_cache"
ORIGINAL_MESSAGE = "original client"
CHANGED_MESSAGE = "changed client"
LANGUAGE_FILES = {
    "ada": ("values.ads", "main.adb"),
    "c": ("values.h", "main.c"),
}


def block(**changes):
    arguments: dict[str, Any] = dict(
        rst_file="lesson.rst",
        line_start=1,
        line_end=8,
        text=Template((DATA / "values.h").read_text()).substitute(value=1),
        language="c",
        project="Example",
        main_file="main.c",
        gnat_version=["default", "example"],
        gnatprove_version=["default", "example"],
        gprbuild_version=["default", "example"],
        compiler_switches=[],
        classes=["c-nocheck"],
        manual_chop=True,
        buttons=["no"],
    )
    arguments.update(changes)
    return blocks.CodeBlock(**arguments)


def own_sources():
    """The explicit contribution supplied to isolated SourceCache unit tests."""
    return [Resource("values.h", ["#define VALUE 1"])]


def section(body, language="c", project="Example", button="run_button", classes=""):
    main = LANGUAGE_FILES[language][1]
    declared = f"   :class: {classes}\n" if classes else ""
    indented = "\n".join("   " + line for line in body.splitlines())

    return (
        f".. code:: {language} project={project} main={main} {button}\n"
        f"{declared}\n{indented}\n\nExplanation.\n\n"
    )


def course(language="ada", value=1, message=ORIGINAL_MESSAGE):
    declaration_name, client_name = LANGUAGE_FILES[language]
    declaration = Template((DATA / declaration_name).read_text()).substitute(
        value=value
    )
    client = Template((DATA / client_name).read_text()).substitute(message=message)

    return section(
        declaration, language, button="no_button", classes=language + "-nocheck"
    ) + section(client, language)


def records(build):
    found = []
    for path in build.rglob(constants.BLOCK_INFO_FILENAME):
        current = blocks.CodeBlock.from_json_file(str(path))
        assert current is not None
        found.append((path, current))

    return sorted(found, key=lambda item: (item[1].rst_file, item[1].line_start))


def run(command, *arguments, cwd, env=None):
    return run_process([command, *map(str, arguments)], cwd=cwd, env=env)


def extract(source, build, monkeypatch):
    build.mkdir(exist_ok=True)
    monkeypatch.chdir(build)

    assert extract_projects.analyze_file(str(source)) is False
    assert Path.cwd() == build

    return records(build)


def client(build):
    found = [(path, current) for path, current in records(build) if current.run_it]
    assert (
        len(found) == 1
    ), "the course fixture must contain exactly one runnable client"
    return found[0]


def checking_evidence(path):
    """Observe both saved checks and the real executable's output."""
    return {
        item: item.read_bytes()
        for item in (
            path.parent / constants.BLOCK_CHECKS_FILENAME,
            path.parent / "run.log",
        )
    }


def recording_expansion(calls):
    """Return a callback that records actual cache misses and supplies sources."""

    def expand():
        calls.append(True)
        return own_sources()

    return expand
