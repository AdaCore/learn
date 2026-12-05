"""Source inputs and deliberate I/O failures for extraction transactions.

The source fixtures define the previous, rejected, and following contributions.
Fault installers intercept one I/O boundary each; the tests independently check
the published source bytes, selected owners, and compiled program's result.
"""

import builtins
import hashlib
import json
from dataclasses import dataclass, field
from pathlib import Path
import shutil

from rst_code_example_pipeline import blocks, constants, extract_projects
from rst_code_example_pipeline import identities

from .identity_helpers import RUN_LOG_NAME, all_bytes, records, run, section

FIXTURES = Path(__file__).parent / "fixtures" / "extraction"
DEPENDENCY_NAME = "values.h"
REJECTED_NAME = "poison.h"
CLIENT_NAME = "main.c"
CLIENT_MESSAGE = "clean source context"
STAGING_PREFIX = ".extract-"
EXTRACTION_CACHE_DIRECTORY = Path(".rst_pipeline") / "extraction"
LATEST_NAME = "latest"
BUILD_NAME = "build"
SELECTION_NAME = "selection.json"
FIRST_PROJECT = "First"
SECOND_PROJECT = "Second"
OTHER_PROJECT = "Other"
TOOL_FAMILIES = ("gnat", "gnatprove", "gprbuild")
TEST_VERSION = "test-version"


def source_file(fixture_name, output_name=None):
    """Create one manual-chop input from a readable source fixture."""
    name = output_name or fixture_name
    return f"!{name}\n{(FIXTURES / fixture_name).read_text()}"


def previous_source():
    return source_file("seed.h", DEPENDENCY_NAME)


def rejected_source():
    return source_file("overwritten.h", DEPENDENCY_NAME) + source_file(REJECTED_NAME)


def client_source():
    return source_file("client.c", CLIENT_NAME)


def unchecked_section(body, **options):
    return section(body, button="no_button", classes="c-nocheck", **options)


def fixture_source_bytes(name):
    """RST examples exclude the fixture file's final line terminator."""
    return (FIXTURES / name).read_bytes().rstrip(b"\n")


def rollback_lesson(*, first_publication=False, rejected_button="run_button"):
    previous = unchecked_section(previous_source())
    rejected = section(rejected_source(), button=rejected_button)
    following = section(client_source())

    if first_publication:
        return rejected + previous + following

    return previous + rejected + following


def build_directory(tmp_path, monkeypatch, name=BUILD_NAME):
    build = tmp_path / name
    build.mkdir()
    monkeypatch.chdir(build)
    return build


def parsed_blocks(source):
    return [
        block
        for block in blocks.Block.get_blocks_from_rst(str(source), source.read_text())
        if isinstance(block, blocks.CodeBlock)
    ]


def assert_no_temporary_sources(build):
    assert not list(build.rglob(STAGING_PREFIX + "*"))


def assert_clean_context(directory):
    assert (directory / DEPENDENCY_NAME).read_bytes() == fixture_source_bytes("seed.h")
    assert not (directory / REJECTED_NAME).exists()


def assert_selected_records(source, build, manifest, published):
    selected = extract_projects.ProjectsList.from_json_file(str(manifest))

    assert selected is not None
    assert selected.records is not None
    assert selected.records[str(source)] == [
        path.relative_to(build).as_posix() for path, _ in published
    ]


def assert_only_successful_contributions_cached(build, published):
    cached = [
        json.loads(path.read_text())
        for path in (build / EXTRACTION_CACHE_DIRECTORY).glob("*.json")
    ]
    expected_text_digests = {
        hashlib.sha512(block.text.encode()).hexdigest() for _, block in published
    }

    assert len(cached) == len(expected_text_digests) == 2
    assert {entry["inputs"]["text_hash"] for entry in cached} == expected_text_digests


def assert_client_runs(build, manifest=None, *, failed_at=None):
    arguments = ["--build-dir", build]

    if manifest is not None:
        arguments += ["--extracted_projects", manifest]

    checked = run("check-code", *arguments, cwd=build)

    output = checked.stdout + checked.stderr
    assert checked.returncode == (0 if failed_at is None else 1), output
    clients = [(path, block) for path, block in records(build) if block.run_it]
    assert len(clients) == 1
    path, block = clients[0]
    assert [failure["line"] for failure in block.accumulation_failures or ()] == (
        [] if failed_at is None else [failed_at]
    )
    assert CLIENT_MESSAGE in (path.parent / RUN_LOG_NAME).read_text()
    if failed_at is not None:
        assert f"Source accumulation failed at {block.rst_file}:{failed_at}" in output
        result = json.loads((path.parent / constants.BLOCK_CHECKS_FILENAME).read_text())
        assert result["status_ok"] is False
        assert result["checks"]["ACCUMULATION"]["status_ok"] is False
        assert result["checks"]["RUN"]["status_ok"] is True


@dataclass
class InjectedFailure:
    """Remember whether the requested boundary was reached before rejection."""

    redirected: Path
    diagnostic: str = "deliberate extraction failure"
    calls: list[str] = field(default_factory=list)
    saved_output: dict[str, bytes] = field(default_factory=dict)

    def reject(self):
        self.calls.append(self.diagnostic)
        raise OSError(self.diagnostic)


def fail_expansion(monkeypatch, failure):
    original = extract_projects.manual_chop

    def chop(lines):
        if f"!{REJECTED_NAME}" in lines:
            failure.reject()

        return original(lines)

    monkeypatch.setattr(extract_projects, "manual_chop", chop)


def return_no_sources(monkeypatch, failure):
    original = extract_projects.manual_chop
    failure.diagnostic = "Failed to chop example"

    def chop(lines):
        if f"!{REJECTED_NAME}" in lines:
            failure.calls.append(failure.diagnostic)
            return []

        return original(lines)

    monkeypatch.setattr(extract_projects, "manual_chop", chop)


def fail_source_write(monkeypatch, failure):
    original = builtins.open

    def open_source(file, mode="r", *args, **kwargs):
        path = Path(file)
        staging = any(part.startswith(STAGING_PREFIX) for part in path.parts)

        if "w" in mode and path.name == REJECTED_NAME and staging:
            assert (path.parent / DEPENDENCY_NAME).read_bytes() == fixture_source_bytes(
                "overwritten.h"
            )
            failure.reject()

        return original(file, mode, *args, **kwargs)

    monkeypatch.setattr(builtins, "open", open_source)


def fail_source_hash(monkeypatch, failure):
    original = identities.source_snapshot

    def snapshot(directory, filenames):
        path = Path(directory)

        if path.name == "sources" and (path / REJECTED_NAME).exists():
            failure.reject()

        return original(directory, filenames)

    monkeypatch.setattr(identities, "source_snapshot", snapshot)


def _fail_install(monkeypatch, failure, *, after_copy):
    original = shutil.copytree

    def install(source, destination, *args, **kwargs):
        path = Path(source)
        installing_rejected = path.name == "sources" and (path / REJECTED_NAME).exists()

        if not installing_rejected:
            return original(source, destination, *args, **kwargs)

        assert Path(destination).name == LATEST_NAME
        assert not Path(destination).exists()
        assert_clean_context(path.parent / "previous")

        if after_copy:
            original(source, destination, *args, **kwargs)
            assert (
                Path(destination) / DEPENDENCY_NAME
            ).read_bytes() == fixture_source_bytes("overwritten.h")
            assert (Path(destination) / REJECTED_NAME).is_file()

        failure.reject()

    monkeypatch.setattr(shutil, "copytree", install)


def fail_before_install(monkeypatch, failure):
    _fail_install(monkeypatch, failure, after_copy=False)


def fail_after_install(monkeypatch, failure):
    _fail_install(monkeypatch, failure, after_copy=True)


def fail_occurrence_snapshot(monkeypatch, failure):
    original = shutil.copy2

    def copy(source, destination, *args, **kwargs):
        path = Path(source)

        if path.parent.name == LATEST_NAME and path.name == REJECTED_NAME:
            failure.reject()

        return original(source, destination, *args, **kwargs)

    monkeypatch.setattr(shutil, "copy2", copy)


def _fail_project(monkeypatch, failure, *, after_write, redirect=False):
    original = extract_projects.write_project_file

    def publish(*args, **kwargs):
        rejected = (Path.cwd() / REJECTED_NAME).exists()

        if rejected and not after_write:
            failure.reject()

        result = original(*args, **kwargs)

        if rejected:
            assert (Path.cwd() / result).is_file()

            if redirect:
                directory = Path.cwd()
                directory.rename(failure.redirected)
                directory.symlink_to(failure.redirected, target_is_directory=True)
                failure.saved_output.update(all_bytes(failure.redirected))

            failure.reject()

        return result

    monkeypatch.setattr(extract_projects, "write_project_file", publish)


def fail_before_project(monkeypatch, failure):
    _fail_project(monkeypatch, failure, after_write=False)


def fail_after_project(monkeypatch, failure):
    _fail_project(monkeypatch, failure, after_write=True)


def fail_redirected_project(monkeypatch, failure):
    _fail_project(monkeypatch, failure, after_write=True, redirect=True)


def _fail_metadata(monkeypatch, failure, *, after_write):
    original = blocks.CodeBlock.to_json_file

    def publish(block, *args, **kwargs):
        rejected = f"!{REJECTED_NAME}" in block.text

        if rejected and not after_write:
            failure.reject()

        result = original(block, *args, **kwargs)

        if rejected:
            assert (Path.cwd() / constants.BLOCK_INFO_FILENAME).is_file()
            failure.reject()

        return result

    monkeypatch.setattr(blocks.CodeBlock, "to_json_file", publish)


def fail_before_metadata(monkeypatch, failure):
    _fail_metadata(monkeypatch, failure, after_write=False)


def fail_after_metadata(monkeypatch, failure):
    _fail_metadata(monkeypatch, failure, after_write=True)


def private_aliases(tools, *, target_exists):
    """Create either valid or dangling aliases owned exclusively by this test."""
    selected = tools / "selected"
    selected.mkdir(parents=True)

    for family in TOOL_FAMILIES:
        target = tools / family / TEST_VERSION

        if target_exists:
            target.mkdir(parents=True)

        (selected / family).symlink_to(target, target_is_directory=True)

    return selected


def alias_snapshot(selected):
    return {
        path.name: (path.readlink(), path.lstat().st_ino) for path in selected.iterdir()
    }
