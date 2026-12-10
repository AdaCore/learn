"""Cached own contributions must preserve current extraction and checking."""

import copy
import hashlib
import json
import os
from pathlib import Path
import subprocess
from types import SimpleNamespace

import pytest

from rst_code_example_pipeline import blocks, constants, extraction_cache as ec
from rst_code_example_pipeline import (
    extract_projects as ep,
    toolchain_info,
    toolchain_setup,
)
from rst_code_example_pipeline.resource import Resource

from . import extraction_helpers as failures
from .extraction_cache_fixtures import (
    DATA,
    LANGUAGE_FILES,
    ORIGINAL_MESSAGE,
    CHANGED_MESSAGE,
    block as _block,
    own_sources,
    section as _section,
    course as _course,
    records as _records,
    run as _run,
    extract as _extract,
    client as _client,
    checking_evidence,
    recording_expansion,
)
from .identity_helpers import legacy_record
from .json_fixtures import DELETE, replace_field
from .toolchain_fixtures import delegating_chopper as _delegating_chopper

BUILD_DIRECTORY = "build"
LESSON_NAME = "lesson.rst"
RUN_LOG_NAME = "run.log"
EXTRACTION_DIRECTORY = "extraction"


def _stored(tmp_path, block=None):
    block = block or _block()
    store = ec.SourceCache(tmp_path)
    contribution = store.prepare(block, own_sources)
    store.publish(contribution)

    assert contribution.key is not None

    path = store.directory / (contribution.key + ".json")

    assert path.is_file()

    return store, block, contribution, path


def _unexpected_expansion():
    pytest.fail("a valid unchanged cache entry must bypass chopping")


# ---------------------------------------------------------------------------
# Saving and validating extracted source contributions
# ---------------------------------------------------------------------------

class TestContributionStorage:
    def test_cold_publish_and_warm_load_preserve_order_and_exact_contents(
        self, tmp_path
    ):
        block = _block()
        own = [
            Resource("z.c", ["first", "", "last", ""]),
            Resource("a.h", ["", "second", "", ""]),
            Resource("empty.h"),
        ]
        store = ec.SourceCache(tmp_path)
        fresh = store.prepare(block, lambda: own)

        expected = [
            ("z.c", "first\n\nlast\n"),
            ("a.h", "\nsecond\n\n"),
            ("empty.h", ""),
        ]
        assert [(source.basename, source.content) for source in fresh.sources] == expected
        assert not fresh.reused
        assert fresh.key is not None
        assert len(fresh.key) == 128
        assert fresh.provenance is not None
        assert fresh.provenance["inputs"]["text_hash"] == block.text_hash
        assert block.text_hash == hashlib.sha512(block.text.encode("utf-8")).hexdigest()
        assert not store.directory.exists(), "prepare must not publish incomplete work"

        store.publish(fresh)
        warm = ec.SourceCache(tmp_path).prepare(block, _unexpected_expansion)

        assert warm.reused
        assert warm.key == fresh.key
        assert warm.provenance == fresh.provenance
        assert [(source.basename, source.content) for source in warm.sources] == expected
        assert warm.sources[0].content.endswith("\n")
        assert warm.sources[1].content.endswith("\n\n")
        assert warm.sources[2].content == ""

        before = {p: p.read_bytes() for p in store.directory.iterdir()}
        store.publish(warm)

        assert {p: p.read_bytes() for p in store.directory.iterdir()} == before

    @pytest.mark.parametrize(
        "field,value",
        [
            ("rst_file", "moved.rst"),
            ("line_start", 300),
            ("line_end", 310),
            ("active", False),
            ("project", "Other"),
            ("main_file", "another.c"),
            ("effective_sources", {"preceding.h": "different context"}),
            ("extraction", {"key": "previous provenance"}),
        ],
    )
    def test_occurrence_and_accumulated_context_do_not_change_own_key(
        self, tmp_path, field, value
    ):
        store, block, original, _ = _stored(tmp_path)
        setattr(block, field, value)
        warm = store.prepare(block, _unexpected_expansion)

        assert warm.reused
        assert warm.key == original.key

    @pytest.mark.parametrize(
        "field,value",
        [
            ("text", "!values.h\n#define VALUE 2\n"),
            ("compiler_switches", ["-gnat2022"]),
            ("language", "ada"),
            ("manual_chop", False),
        ],
    )
    def test_changed_own_inputs_miss(self, tmp_path, monkeypatch, field, value):
        store, block, original, _ = _stored(tmp_path)
        monkeypatch.setattr(
            ec,
            "_tool_identity",
            lambda: {"path": "/tool/gnatchop", "version": "example"},
        )
        setattr(block, field, value)
        calls = []
        changed = store.prepare(block, recording_expansion(calls))

        assert calls == [True]
        assert not changed.reused
        assert changed.key is not None
        assert changed.key != original.key

    def test_force_bypasses_valid_entry_without_changing_provenance(self, tmp_path):
        _, block, original, _ = _stored(tmp_path)
        calls = []
        forced = ec.SourceCache(tmp_path, force=True).prepare(
            block, recording_expansion(calls)
        )

        assert calls == [True]
        assert not forced.reused
        assert forced.key == original.key
        assert forced.provenance == original.provenance

    def test_extraction_metadata_roundtrip_preserves_local_hashes(self, tmp_path):
        _, block, contribution, _ = _stored(tmp_path)
        block.extraction = contribution.provenance
        path = tmp_path / "block.json"
        original_hashes = block.text_hash, block.text_hash_short
        block.to_json_file(str(path))
        restored = blocks.CodeBlock.from_json_file(str(path))

        assert restored is not None
        assert restored.extraction == contribution.provenance
        assert (restored.text_hash, restored.text_hash_short) == original_hashes

    def test_fixed_legacy_record_has_no_extraction_provenance(self, tmp_path):
        legacy = legacy_record(tmp_path / LESSON_NAME)
        expected_hashes = legacy["text_hash"], legacy["text_hash_short"]
        path = tmp_path / "legacy-block.json"
        path.write_text(json.dumps(legacy))

        restored = blocks.CodeBlock.from_json_file(str(path))

        assert restored is not None
        assert restored.extraction is None
        assert (restored.text_hash, restored.text_hash_short) == expected_hashes

    @pytest.mark.parametrize(
        "path,value",
        [
            pytest.param((), [], id="record-is-not-an-object"),
            pytest.param(("schema",), 2, id="unknown-schema"),
            pytest.param(("schema",), True, id="boolean-schema"),
            pytest.param(("schema",), 1.0, id="float-schema"),
            pytest.param(("key",), "0" * 128, id="wrong-key"),
            pytest.param(("inputs", "text_hash"), "changed", id="wrong-text-digest"),
            pytest.param(("inputs", "schema"), True, id="boolean-input-schema"),
            pytest.param(("sources",), {}, id="sources-not-a-list"),
            pytest.param(("sources",), [], id="no-sources"),
            pytest.param(("sources",), [None], id="source-not-an-object"),
            pytest.param(("sources", 0, "name"), None, id="missing-source-name"),
            pytest.param(("sources", 0, "name"), "../values.h", id="escaping-name"),
            pytest.param(
                ("sources", 0, "name"), "values.txt", id="unsupported-extension"
            ),
            pytest.param(("sources", 0, "content"), None, id="content-not-text"),
            pytest.param(("sources", 0, "content_hash"), "wrong", id="wrong-source-digest"),
            pytest.param(("sources", 0, "content_hash"), DELETE, id="absent-source-digest"),
        ],
    )
    def test_damaged_entry_regenerates_instead_of_supplying_sources(
        self, tmp_path, capsys, path, value
    ):
        store, block, _, entry = _stored(tmp_path)
        record = replace_field(json.loads(entry.read_text()), path, value)
        entry.write_text(json.dumps(record))
        calls = []

        def regenerate():
            calls.append(True)
            return own_sources()

        repaired = store.prepare(block, regenerate)

        assert calls == [True]
        assert not repaired.reused
        assert "Rebuilding damaged extraction cache" in capsys.readouterr().out

        store.publish(repaired)

        assert store.prepare(block, _unexpected_expansion).reused

    @pytest.mark.parametrize(
        "contents",
        [
            pytest.param("{", id="invalid-json"),
            pytest.param("[" * 100000 + "0" + "]" * 100000, id="excessive-nesting"),
        ],
    )
    def test_undecodable_entry_regenerates(self, tmp_path, capsys, contents):
        store, block, _, entry = _stored(tmp_path)
        entry.write_text(contents)
        calls = []

        def regenerate():
            calls.append(True)
            return own_sources()

        repaired = store.prepare(block, regenerate)

        assert calls == [True]
        assert not repaired.reused
        assert "Rebuilding damaged extraction cache" in capsys.readouterr().out

        store.publish(repaired)

        assert store.prepare(block, _unexpected_expansion).reused

    def test_missing_and_unreadable_entry_regenerate(
        self, tmp_path, monkeypatch, capsys
    ):
        store, block, _, path = _stored(tmp_path)
        path.unlink()
        calls = []
        fresh = store.prepare(block, recording_expansion(calls))

        assert calls == [True]
        assert not fresh.reused

        store.publish(fresh)
        read = Path.read_text

        def denied(candidate, *args, **kwargs):
            if candidate == path:
                raise OSError("cache cannot be read")

            return read(candidate, *args, **kwargs)

        monkeypatch.setattr(Path, "read_text", denied)
        repaired = store.prepare(block, recording_expansion(calls))

        assert calls == [True, True]
        assert not repaired.reused
        assert "cache cannot be read" in capsys.readouterr().out

    @pytest.mark.parametrize(
        "damage",
        [
            "short",
            "upper",
            "path",
            "mismatch",
            "inputs",
            "missing_inputs",
            "no_sources",
            "no_provenance",
        ],
    )
    def test_invalid_publication_is_warning_without_entry(
        self, tmp_path, capsys, damage
    ):
        store = ec.SourceCache(tmp_path)
        block = _block()
        contribution = store.prepare(block, own_sources)

        assert contribution.key is not None
        assert contribution.provenance is not None

        if damage in {"short", "upper", "path"}:
            contribution.key = {"short": "abc", "upper": "A" * 128, "path": "../escape"}[
                damage
            ]
        elif damage == "mismatch":
            contribution.provenance["key"] = "0" * 128
        elif damage == "inputs":
            contribution.provenance["inputs"]["text_hash"] = "wrong"
        elif damage == "missing_inputs":
            contribution.provenance.pop("inputs")
        elif damage == "no_sources":
            contribution.sources = []
        else:
            contribution.provenance = None

        store.publish(contribution)

        assert not list(tmp_path.rglob("*.json"))
        assert "Extraction cache was not saved" in capsys.readouterr().out

    @pytest.mark.parametrize("failure", ["mkdir", "write", "replace", "cleanup"])
    def test_publication_errors_warn_and_keep_existing_entry(
        self, tmp_path, monkeypatch, capsys, failure
    ):
        store, block, _, path = _stored(tmp_path)
        original = path.read_bytes()
        fresh = ec.SourceCache(tmp_path, force=True).prepare(block, own_sources)
        if failure == "mkdir":
            mkdir = Path.mkdir

            def denied(directory, *args, **kwargs):
                if directory == store.directory:
                    raise OSError("cache directory denied")

                return mkdir(directory, *args, **kwargs)

            monkeypatch.setattr(Path, "mkdir", denied)
        elif failure == "write":

            def denied_dump(*args, **kwargs):
                raise OSError("cache write denied")

            monkeypatch.setattr(ec.json, "dump", denied_dump)
        else:

            def denied_replace(*args, **kwargs):
                raise OSError("cache replacement denied")

            monkeypatch.setattr(ec.os, "replace", denied_replace)
            if failure == "cleanup":
                unlink = Path.unlink

                def denied_unlink(candidate, *args, **kwargs):
                    if candidate.name.startswith(".pending-"):
                        raise OSError("cache temporary cleanup denied")

                    return unlink(candidate, *args, **kwargs)

                monkeypatch.setattr(Path, "unlink", denied_unlink)

        store.publish(fresh)

        assert path.read_bytes() == original

        output = capsys.readouterr().out

        assert "Extraction cache was not saved" in output

        pending = list(store.directory.glob(".pending-*"))
        if failure == "cleanup":
            assert len(pending) == 1
            assert "Temporary extraction cache was not removed" in output
        else:
            assert pending == []

    def test_unresolvable_cache_directory_preserves_cached_sources(self, tmp_path, monkeypatch):
        store, block, previous, path = _stored(tmp_path)
        before = (path.read_bytes(), path.stat().st_mtime_ns)
        resolve = Path.resolve

        def denied(directory, *args, **kwargs):
            if directory == store.directory:
                raise PermissionError("cache directory unavailable")
            return resolve(directory, *args, **kwargs)

        monkeypatch.setattr(Path, "resolve", denied)

        def expand():
            return [Resource("z.c", ["int zero;"]), Resource("a.h", ["/* second */"])]

        fresh = store.prepare(block, expand)
        assert fresh.key is None and not fresh.reused
        assert [(source.basename, source.content) for source in fresh.sources] == [
            ("z.c", "int zero;"), ("a.h", "/* second */"),
        ]
        assert (path.read_bytes(), path.stat().st_mtime_ns) == before
        path.unlink()
        store.publish(previous)
        assert not path.exists()

    @pytest.mark.parametrize("when", ["prepare", "publish"])
    def test_cache_directory_escape_does_not_read_or_write_external_state(
        self, tmp_path, capsys, when
    ):
        root, outside = tmp_path / BUILD_DIRECTORY, tmp_path / "outside"
        root.mkdir()
        outside.mkdir()
        sentinel = outside / "untouched"
        sentinel.write_bytes(b"external evidence")
        store = ec.SourceCache(root)
        block = _block()
        contribution = store.prepare(block, own_sources)
        (root / ec.STATE_DIRECTORY).symlink_to(outside, target_is_directory=True)
        if when == "prepare":
            contribution = store.prepare(block, own_sources)

            assert contribution.key is None
            assert not contribution.reused

        store.publish(contribution)

        assert sentinel.read_bytes() == b"external evidence"
        assert sorted(p.name for p in outside.iterdir()) == ["untouched"]
        assert "escapes the build directory" in capsys.readouterr().out


# ---------------------------------------------------------------------------
# Inputs that determine extraction identity
# ---------------------------------------------------------------------------

class TestExtractionIdentity:
    def test_manual_contribution_needs_no_compiler_identity(
        self, tmp_path, monkeypatch
    ):
        def forbidden():
            pytest.fail("manual chopping must not query a compiler executable")

        monkeypatch.setattr(ec, "_tool_identity", forbidden)
        _, block, original, _ = _stored(tmp_path)
        block.gnat_version = ["selected", "unavailable"]

        assert (
            ec.SourceCache(tmp_path).prepare(block, _unexpected_expansion).key
            == original.key
        )

    @pytest.mark.parametrize(
        "change", ["tool_path", "tool_version", "selection", "configuration"]
    )
    def test_relevant_provenance_changes_miss(self, tmp_path, monkeypatch, change):
        identity = {"path": "/tools/gnatchop", "version": "version one"}
        monkeypatch.setattr(ec, "_tool_identity", lambda env=None: dict(identity))
        block = _block(manual_chop=False, language="ada")
        store, _, original, _ = _stored(tmp_path, block)

        if change == "tool_path":
            identity["path"] = "/other/gnatchop"
        elif change == "tool_version":
            identity["version"] = "version two"
        elif change == "selection":
            block.gnat_version = ["selected", "different"]
        else:
            monkeypatch.setitem(toolchain_info.TOOLCHAIN_PATH, "root", "/other/tools")

        calls = []

        def regenerate():
            calls.append(True)
            return own_sources()

        changed = store.prepare(block, regenerate)

        assert calls == [True]
        assert changed.key is not None
        assert changed.key != original.key
        assert not changed.reused

    @pytest.mark.parametrize(
        "dependency",
        [
            "blocks.py",
            "chop.py",
            "resource.py",
            "constants.py",
            "identities.py",
            "extract_projects.py",
            "execution.py",
            "extraction_cache.py",
            "compiler_inputs.py",
            "incremental.py",
            "toolchain_setup.py",
            "toolchain_info.py",
            "inventory.py",
            "catalog.py",
            "data/toolchain.ini",
        ],
    )
    def test_each_extraction_revision_dependency_invalidates_own_contribution(
        self, tmp_path, monkeypatch, dependency
    ):
        store, block, original, _ = _stored(tmp_path)
        target = Path(ec.__file__).parent / dependency
        read = Path.read_bytes

        def revised(path):
            content = read(path)
            return (
                content + b"\nchanged fixture revision\n" if path == target else content
            )

        monkeypatch.setattr(Path, "read_bytes", revised)
        calls = []

        def regenerate():
            calls.append(True)
            return own_sources()

        changed = store.prepare(block, regenerate)

        assert calls == [True]
        assert changed.key is not None
        assert changed.key != original.key
        assert not changed.reused

    @pytest.mark.parametrize("unknown", ["tool", "revision", "configuration"])
    def test_unknown_identity_expands_without_a_reusable_entry(
        self, tmp_path, monkeypatch, unknown
    ):
        block = _block(manual_chop=False)
        monkeypatch.setattr(
            ec, "_tool_identity", lambda: {"path": "/tool", "version": "one"}
        )
        if unknown == "tool":
            monkeypatch.setattr(ec, "_tool_identity", lambda: None)
        elif unknown == "revision":
            read = Path.read_bytes

            def missing(path):
                if path.name == "resource.py":
                    raise OSError("extractor identity unavailable")

                return read(path)

            monkeypatch.setattr(Path, "read_bytes", missing)
        else:
            monkeypatch.setitem(toolchain_info.TOOLCHAIN_PATH, "root", object())

        store = ec.SourceCache(tmp_path)
        calls = []
        contribution = store.prepare(block, recording_expansion(calls))

        assert calls == [True]
        assert contribution.key is None
        assert contribution.provenance is None

        store.publish(contribution)

        assert not store.directory.exists()

    @pytest.mark.parametrize("output", ["", "<unknown>\n", "version one\nextra output"])
    def test_real_tool_identity_requires_known_version(
        self, tmp_path, monkeypatch, output
    ):
        executable = tmp_path / "gnatchop"
        executable.write_text("not invoked by this isolated identity test")
        monkeypatch.setattr(
            toolchain_setup, "executable", lambda name, env=None: str(executable)
        )
        calls = []

        def version(command, **kwargs):
            calls.append((command, kwargs))
            return SimpleNamespace(stdout=output)

        monkeypatch.setattr(ec.subprocess, "run", version)
        actual = ec._tool_identity()

        assert len(calls) == 1
        command, options = calls[0]
        assert command == [str(executable), "--version"]
        assert options["timeout"] == 5
        assert options["check"] is True
        assert actual == (
            {"path": str(executable), "version": "version one"}
            if output.startswith("version")
            else None
        )

    @pytest.mark.parametrize(
        "failure", ["missing", "resolve", "oserror", "value", "process", "timeout"]
    )
    def test_unavailable_tool_identity_is_unknown(self, tmp_path, monkeypatch, failure):
        executable = tmp_path / "gnatchop"
        if failure != "resolve":
            executable.write_text("placeholder")

        monkeypatch.setattr(
            toolchain_setup,
            "executable",
            lambda name, env=None: None if failure == "missing" else str(executable),
        )

        def unavailable(*args, **kwargs):
            errors = dict(
                oserror=OSError("cannot execute"),
                value=ValueError("unknown version"),
                process=subprocess.CalledProcessError(1, "gnatchop"),
                timeout=subprocess.TimeoutExpired("gnatchop", 5),
            )
            raise errors[failure]

        monkeypatch.setattr(ec.subprocess, "run", unavailable)

        assert ec._tool_identity() is None


# ---------------------------------------------------------------------------
# Reusing and rebuilding extracted sources
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestExtractionReuse:
    @pytest.fixture(params=["ada", "c"])
    def cached_course(self, tmp_path, monkeypatch, request):
        source = tmp_path / LESSON_NAME
        build = tmp_path / BUILD_DIRECTORY
        language = request.param
        source.write_text(_course(language))
        function = "real_gnatchop" if language == "ada" else "manual_chop"
        original = getattr(ep, function)
        calls = []

        def chop(lines, *args, **kwargs):
            calls.append("\n".join(lines))
            return original(lines, *args, **kwargs)

        monkeypatch.setattr(ep, function, chop)
        _extract(source, build, monkeypatch)

        assert len(calls) == 2

        return SimpleNamespace(
            source=source, build=build, language=language, calls=calls
        )

    def test_real_warm_extraction_preserves_checks_and_run_output(
        self, cached_course, tmp_path, monkeypatch
    ):
        case = cached_course
        first = _run("check-code", "--build-dir", case.build, cwd=tmp_path)

        assert first.returncode == 0, first.stdout + first.stderr

        path, block = _client(case.build)
        evidence = checking_evidence(path)
        provenance = copy.deepcopy(block.extraction)

        assert ORIGINAL_MESSAGE in (path.parent / RUN_LOG_NAME).read_text()

        _extract(case.source, case.build, monkeypatch)

        assert len(case.calls) == 2, "warm extraction must perform no chopping"
        assert _client(case.build)[1].extraction == provenance

        warm = _run("check-code", "--build-dir", case.build, "--verbose", cwd=tmp_path)

        assert warm.returncode == 0, warm.stdout + warm.stderr
        assert "already checked" in warm.stdout
        assert checking_evidence(path) == evidence

    def test_changed_client_reuses_declaration_and_restores_its_sources(
        self, cached_course, tmp_path, monkeypatch
    ):
        case = cached_course
        case.source.write_text(_course(case.language, message=CHANGED_MESSAGE))

        _extract(case.source, case.build, monkeypatch)

        assert len(case.calls) == 3
        assert CHANGED_MESSAGE in case.calls[-1]

        changed = _run("check-code", "--build-dir", case.build, cwd=tmp_path)

        assert changed.returncode == 0, changed.stdout + changed.stderr

        path, block = _client(case.build)

        assert set(block.effective_sources or {}) == set(LANGUAGE_FILES[case.language])
        assert CHANGED_MESSAGE in (path.parent / RUN_LOG_NAME).read_text()

    def test_changed_declaration_reuses_client_bytes_but_changes_its_runtime_result(
        self, cached_course, tmp_path, monkeypatch
    ):
        case = cached_course
        case.source.write_text(_course(case.language, value=2))

        _extract(case.source, case.build, monkeypatch)

        assert len(case.calls) == 3
        assert ORIGINAL_MESSAGE not in case.calls[-1]

        failed = _run("check-code", "--build-dir", case.build, cwd=tmp_path)

        assert failed.returncode == 1, failed.stdout + failed.stderr

        path, _ = _client(case.build)
        declaration = path.parent / LANGUAGE_FILES[case.language][0]
        changed_value = "Integer := 2" if case.language == "ada" else "VALUE 2"

        assert changed_value in declaration.read_text()

    @pytest.mark.parametrize("damage", ["source", "project", "metadata", "cache"])
    def test_retained_damage_is_repaired_from_valid_own_contributions(
        self, tmp_path, monkeypatch, damage
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_DIRECTORY
        source.write_text(_course("c"))
        original = ep.manual_chop
        calls = []

        def chop(lines):
            calls.append(True)
            return original(lines)

        monkeypatch.setattr(ep, "manual_chop", chop)
        _extract(source, build, monkeypatch)
        path, block = _client(build)

        assert len(calls) == 2
        assert block.extraction is not None

        if damage == "source":
            (path.parent / "main.c").unlink()
        elif damage == "project":
            assert block.project_filename is not None

            (path.parent / block.project_filename).write_text("damaged project")
        elif damage == "metadata":
            path.unlink()
        else:
            entry = (
                build
                / ec.STATE_DIRECTORY
                / EXTRACTION_DIRECTORY
                / (block.extraction["key"] + ".json")
            )
            record = json.loads(entry.read_text())
            record["sources"][0]["content_hash"] = "damaged"
            entry.write_text(json.dumps(record))

        _extract(source, build, monkeypatch)

        assert len(calls) == (3 if damage == "cache" else 2)

        repaired = _run("check-code", "--build-dir", build, cwd=tmp_path)

        assert repaired.returncode == 0, repaired.stdout + repaired.stderr

        path, _ = _client(build)

        assert "original client" in (path.parent / RUN_LOG_NAME).read_text()
        assert not list((build / ec.STATE_DIRECTORY).rglob(".pending-*"))

    @pytest.mark.parametrize(
        "install_failure",
        [
            failures.fail_source_write,
            failures.fail_after_project,
            failures.fail_after_metadata,
        ],
        ids=["source", "project", "metadata"],
    )
    def test_failed_first_extraction_does_not_cache_the_retry(
        self, tmp_path, monkeypatch, install_failure
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_DIRECTORY
        body = failures.rejected_source() + (DATA / "retry.c").read_text()
        source.write_text(_section(body))
        failure = failures.InjectedFailure(tmp_path / "saved-publication")
        build.mkdir()
        monkeypatch.chdir(build)
        original_chop = ep.manual_chop
        calls = []

        def chop(lines):
            calls.append(True)
            return original_chop(lines)

        monkeypatch.setattr(ep, "manual_chop", chop)
        with monkeypatch.context() as fault:
            install_failure(fault, failure)

            assert ep.analyze_file(str(source)) is True

        assert failure.calls == [failure.diagnostic]
        assert calls == [True]
        assert not _records(build)
        assert not list(
            (build / ec.STATE_DIRECTORY / EXTRACTION_DIRECTORY).glob("*.json")
        )

        _extract(source, build, monkeypatch)

        assert calls == [True, True], "failed work must not supply a warm retry"

        checked = _run("check-code", "--build-dir", build, cwd=tmp_path)

        assert checked.returncode == 0, checked.stdout + checked.stderr
        assert "retry ran" in (_client(build)[0].parent / RUN_LOG_NAME).read_text()

    def test_unwritable_cache_warns_without_failing_successful_extraction(
        self, tmp_path, monkeypatch, capsys
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_DIRECTORY
        source.write_text(_course("c"))
        directory = build / ec.STATE_DIRECTORY / EXTRACTION_DIRECTORY
        directory.mkdir(parents=True)
        directory.chmod(0o500)
        original = ep.manual_chop
        calls = []

        def chop(lines):
            calls.append(True)
            return original(lines)

        monkeypatch.setattr(ep, "manual_chop", chop)
        try:
            assert not os.access(directory, os.W_OK)

            _extract(source, build, monkeypatch)

            assert len(calls) == 2
            assert not list(directory.iterdir())
            assert "Extraction cache was not saved" in capsys.readouterr().out

            checked = _run("check-code", "--build-dir", build, cwd=tmp_path)

            assert checked.returncode == 0, checked.stdout + checked.stderr
        finally:
            directory.chmod(0o755)
        _extract(source, build, monkeypatch)

        assert len(calls) == 4
        assert len(list(directory.glob("*.json"))) == 2

    @pytest.mark.parametrize(
        "button,diagnostic",
        [("prove_button", "Wrong language"), ("", "Expected at least")],
    )
    def test_valid_cached_bytes_do_not_bypass_invalid_declarations(
        self, tmp_path, monkeypatch, capsys, button, diagnostic
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_DIRECTORY
        body = "!main.c\nint main(void) { return 0; }"
        source.write_text(_section(body, button="no_button", classes="c-nocheck"))
        _extract(source, build, monkeypatch)
        entries = {
            p: p.read_bytes()
            for p in (build / ec.STATE_DIRECTORY / EXTRACTION_DIRECTORY).glob("*.json")
        }

        assert len(entries) == 1

        source.write_text(_section(body, button=button))
        monkeypatch.setattr(
            ep,
            "manual_chop",
            lambda lines: pytest.fail("cached declaration must be validated first"),
        )

        assert ep.analyze_file(str(source)) is True
        assert diagnostic in capsys.readouterr().out
        assert not _records(build)
        assert {p: p.read_bytes() for p in entries} == entries


# ---------------------------------------------------------------------------
# Extraction reuse through installed commands
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestInstalledExtractionCache:
    def test_normal_warm_extraction_and_force_have_separate_chopping_effects(
        self, tmp_path
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_DIRECTORY
        source.write_text(_course())
        environment, counter = _delegating_chopper(tmp_path)
        command = ("--build-dir", build, source)
        cold = _run("extract-code", *command, cwd=tmp_path, env=environment)

        assert cold.returncode == 0, cold.stdout + cold.stderr
        assert len(counter.read_text().splitlines()) == 2

        checked = _run(
            "check-code", "--build-dir", build, cwd=tmp_path, env=environment
        )

        assert checked.returncode == 0, checked.stdout + checked.stderr

        path, _ = _client(build)
        evidence = {
            p: p.read_bytes()
            for p in (
                path.parent / constants.BLOCK_CHECKS_FILENAME,
                path.parent / RUN_LOG_NAME,
            )
        }
        for extra, expected_calls in (((), 2), (("--force-extraction",), 4)):
            extracted = _run(
                "extract-code", *extra, *command, cwd=tmp_path, env=environment
            )

            assert extracted.returncode == 0, extracted.stdout + extracted.stderr
            assert len(counter.read_text().splitlines()) == expected_calls

            warm = _run(
                "check-code",
                "--build-dir",
                build,
                "--verbose",
                cwd=tmp_path,
                env=environment,
            )

            assert warm.returncode == 0
            assert "already checked" in warm.stdout
            assert {p: p.read_bytes() for p in evidence} == evidence

        wrong_scope = _run(
            "check-code", "--build-dir", build, "--force-extraction", cwd=tmp_path
        )

        assert wrong_scope.returncode == 2
        assert "unrecognized arguments" in wrong_scope.stderr


@pytest.mark.parametrize("option", ["-gnatec", "-gnatec="])
def test_gnatchop_identity_includes_external_configuration(tmp_path, option):
    _, block, _, _ = _stored(tmp_path)
    block.manual_chop = False
    config = tmp_path / "custom.adc"
    block.compiler_switches = [option + str(config)]
    tool = {"path": "/test/gnatchop", "version": "fixture"}
    config.write_text("pragma Ada_2022;")
    before = ec.inputs(block, tool)
    assert before is not None
    config.write_text("invalid pragma")
    after = ec.inputs(block, tool)
    assert after is not None and after != before
    config.unlink()
    assert ec.inputs(block, tool) is None
    block.compiler_switches = [option + "custom.adc"]
    assert ec.inputs(block, tool) is None


@pytest.mark.parametrize("switch", ["-gnataec=/opt/pragmas.adc", "-gnatep=/opt/data.def"])
def test_unidentified_compiler_file_options_require_fresh_chopping(tmp_path, switch):
    _, block, _, _ = _stored(tmp_path)
    block.manual_chop = False
    block.compiler_switches = [switch]
    assert ec.inputs(block, {"path": "/test/gnatchop", "version": "fixture"}) is None
