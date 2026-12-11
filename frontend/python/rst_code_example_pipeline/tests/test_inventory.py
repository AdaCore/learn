"""Persistent source ownership must describe extraction and actual checking."""

import copy
import hashlib
import json
import math
from pathlib import Path
import shutil
from typing import Any

import pytest

from rst_code_example_pipeline import blocks, catalog, check_projects, checks, constants
from rst_code_example_pipeline import extract_projects as ep, identities, inventory
from .catalog_helpers import legacy_store, replace_result_payload
from .catalog_test_fixtures import _published
from .inventory_helpers import (
    BUILD_NAME,
    FIXTURES,
    SCHEMA_REFERENCE,
    SOURCE_NAME,
    PROJECT_FILENAME,
    PRAGMA_FILENAME,
    sha as _sha,
    write_record as _write_record,
    stored as _stored,
    schema_sources,
    retained_sources,
)
from .json_fixtures import DELETE, replace_field
from .identity_helpers import (
    LESSON_NAME,
    PROJECT_NAME,
    RUN_LOG_NAME,
    SELECTION_NAME,
    WARM_CHECK_MESSAGE,
)


# ---------------------------------------------------------------------------
# Source and project content identities
# ---------------------------------------------------------------------------

class TestInventoryIdentity:
    def test_real_output_bytes_roundtrip_without_parsing_sources(
        self, tmp_path, monkeypatch
    ):
        store, source, reference, path, block = _stored(tmp_path)
        entry = store.sources[str(source)]
        record = entry["records"][reference]

        assert entry["source_hash"] == _sha(source.read_bytes())
        assert entry["complete"] is True
        assert record["metadata_hash"] == _sha(path.read_bytes())
        assert record["text_hash"] == hashlib.sha512(block.text.encode()).hexdigest()
        assert record["files"] == {
            name: _sha((path.parent / name).read_bytes())
            for name in [SOURCE_NAME, PROJECT_FILENAME, PRAGMA_FILENAME]
        }
        assert record["block"] == vars(block)
        assert record["check"] is None
        assert len(record["fingerprint"]) == 128
        assert set(entry["projects"]) == {PROJECT_NAME}

        monkeypatch.setattr(
            blocks.Block,
            "get_blocks_from_rst",
            lambda *args: pytest.fail("loading inventory must not parse source RST"),
        )
        loaded = inventory.Inventory(store.root)

        assert loaded.sources == store.sources

        before = store.path.read_bytes()
        loaded.save()

        assert store.path.read_bytes() == before

    @pytest.mark.parametrize(
        "field,value",
        [
            ("rst_file", "/another/lesson.rst"),
            ("line_start", 100),
            ("line_end", 120),
            ("active", False),
            ("text_hash", "forced local hash"),
            ("text_hash_short", "forced local short hash"),
            ("accumulated_text_hash", "forced accumulated hash"),
            ("accumulated_text_hash_short", "forced accumulated short hash"),
            ("extraction", {"key": "changed provenance"}),
        ],
    )
    def test_location_public_hashes_and_extraction_do_not_change_content_identity(
        self, tmp_path, field, value
    ):
        store, source, reference, _, _ = _stored(tmp_path)
        record = store.sources[str(source)]["records"][reference]
        changed = copy.deepcopy(record["block"])
        changed[field] = value

        assert (
            inventory.record_fingerprint(changed, record["files"])
            == record["fingerprint"]
        )

    @pytest.mark.parametrize(
        "change", ["text", "switch", "context", "source", "project", "pragma"]
    )
    def test_effective_declarations_and_bytes_change_independent_identity(
        self, tmp_path, change
    ):
        store, source, reference, path, _ = _stored(tmp_path)
        old = store.sources[str(source)]["records"][reference]
        if change in {"text", "switch", "context"}:
            block = blocks.CodeBlock.from_json_file(str(path))

            assert block is not None

            if change == "text":
                block.text += "// different input"
            elif change == "switch":
                block.compiler_switches.append("-Wall")
            else:
                block.effective_sources = {SOURCE_NAME: "changed context"}

            block.to_json_file(str(path))
        else:
            name = {
                "source": SOURCE_NAME,
                "project": PROJECT_FILENAME,
                "pragma": PRAGMA_FILENAME,
            }[change]
            with (path.parent / name).open("ab") as output:
                output.write(b"\nchanged bytes")

        current = store.record(reference, str(source))

        assert current["fingerprint"] != old["fingerprint"]
        assert current["block"]["text_hash"] == old["block"]["text_hash"]
        assert current["block"]["text_hash_short"] == old["block"]["text_hash_short"]

    @pytest.mark.parametrize(
        "vector",
        json.loads((FIXTURES / "project-fingerprints.json").read_text()),
        ids=lambda vector: vector["name"],
    )
    def test_project_identity_matches_independent_golden_vectors(self, vector):
        assert inventory.project_fingerprints(vector["records"]) == vector["expected"]

    def test_same_occurrence_changed_content_changes_project_identity(self, tmp_path):
        store, source, reference, path, block = _stored(tmp_path)
        original = copy.deepcopy(store.sources[str(source)])
        public_md5 = block.accumulated_text_hash_short

        (path.parent / SOURCE_NAME).write_text("int main(void) { return 1; }\n")
        store.replace_source(str(source), _sha(source.read_bytes()), [reference], True)

        current = store.sources[str(source)]

        assert current["records"][reference]["block"]["accumulated_text_hash_short"] == public_md5
        assert (
            current["records"][reference]["fingerprint"]
            != original["records"][reference]["fingerprint"]
        )
        assert current["projects"][PROJECT_NAME] != original["projects"][PROJECT_NAME]


# ---------------------------------------------------------------------------
# Validating the saved inventory format
# ---------------------------------------------------------------------------

class TestInventorySchema:
    @pytest.mark.parametrize(
        "path,value",
        [
            pytest.param((), [], id="mapping"),
            pytest.param(("__SOURCE__",), [], id="entry"),
            pytest.param(("__SOURCE__", "complete"), 1, id="nonboolean-complete"),
            pytest.param(("__SOURCE__", "source_hash"), None, id="missing-digest"),
            pytest.param(("__SOURCE__", "source_hash"), DELETE, id="absent-digest-key"),
            pytest.param(("__SOURCE__", "source_hash"), "not a digest", id="digest"),
            pytest.param(("__SOURCE__", "source_hash"), "a" * 64, id="incomplete-source-hash"),
            pytest.param(("__SOURCE__", "records"), [], id="records"),
            pytest.param(("__SOURCE__", "records", SCHEMA_REFERENCE), [], id="record"),
            pytest.param(
                ("__SOURCE__", "records", SCHEMA_REFERENCE, "block"), [], id="block"
            ),
            pytest.param(
                ("__SOURCE__", "records", SCHEMA_REFERENCE, "block", "rst_file"),
                "/other.rst",
                id="owner",
            ),
            pytest.param(
                ("__SOURCE__", "records", SCHEMA_REFERENCE, "block", "project"),
                "",
                id="project",
            ),
            pytest.param(
                ("__SOURCE__", "records", SCHEMA_REFERENCE, "block", "line_start"),
                True,
                id="line-type",
            ),
            pytest.param(
                ("__SOURCE__", "records", SCHEMA_REFERENCE, "block", "line_end"),
                4,
                id="line-order",
            ),
            pytest.param(
                ("__SOURCE__", "records", SCHEMA_REFERENCE, "block", "occurrence_id"),
                "a" * 64,
                id="removed-identity",
            ),
            pytest.param(
                ("__SOURCE__", "records", SCHEMA_REFERENCE, "block", "accumulated_text_hash"),
                None, id="missing-complete-digest",
            ),
            pytest.param(
                ("__SOURCE__", "records", SCHEMA_REFERENCE, "block", "accumulated_text_hash"),
                "a" * 127, id="short-complete-digest",
            ),
            pytest.param(
                ("__SOURCE__", "records", SCHEMA_REFERENCE, "block", "accumulated_text_hash_short"),
                None, id="missing-public-digest",
            ),
            pytest.param(
                ("__SOURCE__", "records", SCHEMA_REFERENCE, "metadata_hash"),
                "bad",
                id="metadata",
            ),
            pytest.param(
                ("__SOURCE__", "records", SCHEMA_REFERENCE, "metadata_hash"),
                "a" * 64,
                id="incomplete-metadata-hash",
            ),
            pytest.param(
                ("__SOURCE__", "records", SCHEMA_REFERENCE, "text_hash"),
                "0" * 128,
                id="text",
            ),
            pytest.param(
                ("__SOURCE__", "records", SCHEMA_REFERENCE, "text_hash"),
                "0" * 64,
                id="incomplete-text-hash",
            ),
            pytest.param(
                ("__SOURCE__", "records", SCHEMA_REFERENCE, "files"), [], id="files"
            ),
            pytest.param(
                ("__SOURCE__", "records", SCHEMA_REFERENCE, "files", "../outside.c"),
                "0" * 128,
                id="filename",
            ),
            pytest.param(
                ("__SOURCE__", "records", SCHEMA_REFERENCE, "files", SOURCE_NAME),
                "bad",
                id="file-digest",
            ),
            pytest.param(
                ("__SOURCE__", "records", SCHEMA_REFERENCE, "fingerprint"),
                "0" * 128,
                id="fingerprint",
            ),
            pytest.param(("__SOURCE__", "projects"), {}, id="projects"),
            pytest.param(
                ("__SOURCE__", "records", SCHEMA_REFERENCE, "check"), [], id="check"
            ),
        ],
    )
    def test_malformed_inventory_cannot_become_an_empty_success(
        self, tmp_path, path, value
    ):
        source = tmp_path / LESSON_NAME
        sources = schema_sources(source)
        actual_path = tuple(
            str(source) if part == "__SOURCE__" else part for part in path
        )
        damaged = replace_field(sources, actual_path, value)

        with pytest.raises((ValueError, TypeError)):
            inventory.validate_sources(damaged)

    def test_fixed_schema_fixture_is_valid_without_capture_or_serialization(
        self, tmp_path
    ):
        sources = schema_sources(tmp_path / LESSON_NAME)

        assert inventory.validate_sources(sources) is sources

    def test_consistent_project_digest_cannot_authorize_false_record_identity(
        self, tmp_path
    ):
        source = tmp_path / LESSON_NAME
        sources = schema_sources(source)
        invalid_identity = json.loads(
            (FIXTURES / "inconsistent-record-identity.json").read_text()
        )
        entry = sources[str(source)]
        entry["records"][SCHEMA_REFERENCE]["fingerprint"] = invalid_identity[
            "record_fingerprint"
        ]
        entry["projects"][PROJECT_NAME] = invalid_identity["project_fingerprint"]

        with pytest.raises(ValueError, match="block identity"):
            inventory.validate_sources(sources)

    def test_relative_source_owner_is_rejected(self, tmp_path):
        source = tmp_path / LESSON_NAME
        sources = schema_sources(source)
        sources["relative.rst"] = sources.pop(str(source))

        with pytest.raises(ValueError):
            inventory.validate_sources(sources)

    @pytest.mark.parametrize(
        "reference",
        [
            "/absolute/block_info.json",
            "projects/../Example/a/block_info.json",
            "projects/Example/a/other.json",
            "projects/Other/a/block_info.json",
        ],
        ids=["absolute", "escape", "wrong-filename", "wrong-project-path"],
    )
    def test_invalid_record_reference_is_rejected(self, tmp_path, reference):
        source = tmp_path / LESSON_NAME
        sources = schema_sources(source)
        entry = sources[str(source)]
        entry["records"] = {reference: entry["records"][SCHEMA_REFERENCE]}

        with pytest.raises(ValueError):
            inventory.validate_sources(sources)

    @pytest.mark.parametrize(
        "field,value",
        [
            pytest.param("status_ok", 1, id="nonboolean-status"),
            pytest.param("timestamp", True, id="boolean-time"),
            pytest.param("timestamp", -1, id="negative-time"),
            pytest.param("timestamp", math.inf, id="infinite-time"),
            pytest.param("timestamp", math.nan, id="nan-time"),
            pytest.param("timestamp", 10**400, id="huge-time"),
            pytest.param("fingerprint", "bad", id="check-fingerprint"),
            pytest.param(
                "last_successful",
                {"timestamp": -1, "fingerprint": "1" * 128},
                id="historical-time",
            ),
        ],
    )
    def test_invalid_check_summary_is_rejected(self, tmp_path, field, value):
        source = tmp_path / LESSON_NAME
        sources = schema_sources(source)
        result = {
            "timestamp": 10.0,
            "fingerprint": "1" * 128,
            "status_ok": True,
            "last_successful": None,
        }
        result[field] = value
        sources[str(source)]["records"][SCHEMA_REFERENCE]["check"] = result

        with pytest.raises((ValueError, TypeError)):
            inventory.validate_sources(sources)

    @pytest.mark.parametrize(
        "payload",
        [
            "{",
            "[" * 100000 + "0" + "]" * 100000,
            "[]",
            '{"schema":true,"sources":{}}',
            '{"schema":1.0,"sources":{}}',
            '{"schema":2,"sources":{}}',
        ],
    )
    def test_invalid_core_file_fails_visibly(self, tmp_path, payload):
        store = inventory.Inventory(tmp_path)
        store.path.parent.mkdir()
        store.path.write_text(payload)
        with pytest.raises(ValueError, match="inventory"):
            inventory.Inventory(tmp_path)

    @pytest.mark.parametrize("shape", ["directory", "state_file", "escape", "loop"])
    def test_nonregular_or_unresolvable_core_state_is_rejected(self, tmp_path, shape):
        root, outside = tmp_path / BUILD_NAME, tmp_path / "outside"
        root.mkdir()
        outside.mkdir()
        if shape == "directory":
            (root / ".rst_pipeline" / "inventory.json").mkdir(parents=True)
        elif shape == "state_file":
            (root / ".rst_pipeline").write_text("not a directory")
        else:
            (root / ".rst_pipeline").symlink_to(
                outside if shape == "escape" else ".rst_pipeline"
            )

        with pytest.raises((ValueError, OSError)):
            inventory.Inventory(root)

    def test_unchecked_incomplete_source_can_be_loaded_but_not_complete_without_digest(
        self, tmp_path
    ):
        store = inventory.Inventory(tmp_path)
        source = str(tmp_path / "absent.rst")
        store.invalidate_source(source)

        assert inventory.Inventory(tmp_path).sources[source] == {
            "source_hash": None,
            "complete": False,
            "records": {},
            "projects": {},
        }

        selection = ep.ProjectsList(records={source: []}, sources=store.sources)
        path = tmp_path / "selection.json"
        selection.to_json_file(str(path))
        loaded = ep.ProjectsList.from_json_file(str(path))

        assert loaded is not None
        assert loaded.sources == store.sources


# ---------------------------------------------------------------------------
# Saving inventory changes
# ---------------------------------------------------------------------------

class TestInventoryPublication:
    @pytest.mark.parametrize("failure", ["write", "replace", "cleanup"])
    def test_failed_publication_preserves_prior_file_and_removes_temporary(
        self, tmp_path, monkeypatch, capsys, failure
    ):
        store, source, _, _, _ = _stored(tmp_path)
        before = store.path.read_bytes()
        store.sources[str(source)]["complete"] = False
        expected = copy.deepcopy(store.sources)
        reached = []
        with monkeypatch.context() as patch:
            if failure == "write":

                def denied_write(value, output, **options):
                    reached.append(output.name)
                    raise OSError("inventory write denied")

                patch.setattr(catalog.json, "dump", denied_write)
            else:

                def denied_replace(source_path, destination):
                    assert destination == store.path

                    reached.append(source_path)
                    raise OSError("inventory replace denied")

                patch.setattr(catalog.os, "replace", denied_replace)
                if failure == "cleanup":
                    unlink = Path.unlink

                    def denied(path, *args, **kwargs):
                        if path.name.startswith(".catalog-export-"):
                            raise OSError("temporary cleanup denied")

                        return unlink(path, *args, **kwargs)

                    patch.setattr(Path, "unlink", denied)

            with pytest.raises(catalog.ExportError, match="inventory export failed"):
                store.save()

        assert reached
        assert store.path.read_bytes() == before
        assert inventory.Inventory(store.root).sources == expected

        pending = list(store.path.parent.glob(".catalog-export-*"))

        assert len(pending) == (1 if failure == "cleanup" else 0)

        if failure == "cleanup":
            assert "Catalog export temporary was not removed" in capsys.readouterr().out

        store.catalog.regenerate_exports()

        assert json.loads(store.path.read_text()) == {"schema": 1, "sources": expected}

    def test_redirected_state_after_load_cannot_write_outside_root(self, tmp_path):
        store, _, _, _, _ = _stored(tmp_path)
        outside = tmp_path / "outside"
        outside.mkdir()
        sentinel = outside / "inventory.json"
        sentinel.write_bytes(b"foreign evidence")
        shutil.rmtree(store.path.parent)
        store.path.parent.symlink_to(outside, target_is_directory=True)
        with pytest.raises(ValueError, match="escapes"):
            store.save()

        assert sentinel.read_bytes() == b"foreign evidence"


# ---------------------------------------------------------------------------
# Associating extracted records with source documents
# ---------------------------------------------------------------------------

class TestInventoryOwnership:
    @pytest.mark.parametrize("legacy", [False, True])
    def test_full_empty_source_reconciles_old_project_but_preserves_other_source(
        self, tmp_path, legacy
    ):
        store, source, reference, path, _ = _stored(tmp_path, legacy=legacy)
        other = tmp_path / "other.rst"
        other.write_text("Other source")
        other_ref, other_path, _ = _write_record(store.root, other, project="Unrelated")
        store.replace_source(str(other), _sha(other.read_bytes()), [other_ref], True)
        before = {p: p.read_bytes() for p in other_path.parent.iterdir() if p.is_file()}
        other_entry = copy.deepcopy(store.sources[str(other)])
        if legacy:
            store = legacy_store(store, [source])

        store.replace_source(str(source), _sha(b"No supported code"), [], True)

        assert not path.parent.exists()
        assert store.sources[str(source)]["records"] == {}
        assert store.sources[str(source)]["complete"] is True
        assert store.sources[str(other)] == other_entry
        assert {p: p.read_bytes() for p in before} == before

    @pytest.mark.parametrize(
        "foreign", ["source", "project", "public_hash", "complete_hash"]
    )
    def test_cleanup_warns_and_preserves_a_directory_with_different_metadata(
        self, tmp_path, capsys, foreign
    ):
        store, source, _, path, block = _stored(
            tmp_path, legacy=foreign == "legacy_range"
        )
        if foreign == "source":
            block.rst_file = str(tmp_path / "foreign.rst")
        elif foreign == "project":
            block.project = "Foreign"
        elif foreign == "complete_hash":
            block.accumulated_text_hash = "b" * 128
        elif foreign == "public_hash":
            block.accumulated_text_hash_short = "b" * 32
        else:
            block.line_start += 1

        block.to_json_file(str(path))
        before = {p: p.read_bytes() for p in path.parent.iterdir() if p.is_file()}
        store.replace_source(str(source), _sha(source.read_bytes()), [], True)

        warnings = capsys.readouterr().out
        assert "WARNING" in warnings and str(path.parent) in warnings
        assert "does not match the previous inventory entry" in warnings
        assert {p: p.read_bytes() for p in before} == before

    @pytest.mark.parametrize("retained", [False, True])
    def test_shifted_diagnostic_lines_do_not_protect_an_absent_public_md5(
        self, tmp_path, retained
    ):
        store, source, _, path, block = _stored(tmp_path)
        if retained:
            store.invalidate_source(str(source))
        block.line_start += 20
        block.line_end += 20
        block.to_json_file(str(path))
        store.replace_source(str(source), _sha(b"No current example"), [], True)
        assert not path.parent.exists()

    def test_partial_same_bytes_retains_rows_but_changed_bytes_retain_only_physical_outputs(
        self, tmp_path
    ):
        store, source, first, first_path, _ = _stored(tmp_path)
        second, _, _ = _write_record(store.root, source, ordinal=1)
        source_digest = _sha(source.read_bytes())
        store.replace_source(str(source), source_digest, [first, second], True)
        first_bytes = first_path.read_bytes()
        store.replace_source(str(source), source_digest, [second], False, partial=True)

        assert set(store.sources[str(source)]["records"]) == {first, second}
        assert store.sources[str(source)]["complete"] is False

        source.write_bytes(b"Changed source")
        store.replace_source(
            str(source), _sha(source.read_bytes()), [second], False, partial=True
        )

        assert set(store.sources[str(source)]["records"]) == {second}
        assert first_path.read_bytes() == first_bytes

    def test_resolved_current_reference_is_never_pruned_as_obsolete_alias(
        self, tmp_path
    ):
        store, source, reference, path, _ = _stored(tmp_path)
        alias_directory = path.parent.parent / "alias"
        alias_directory.symlink_to(path.parent, target_is_directory=True)
        alias = (alias_directory / path.name).relative_to(store.root).as_posix()
        store.replace_source(str(source), _sha(source.read_bytes()), [alias], True)

        assert path.is_file()

    def test_replacing_an_old_alias_with_its_target_preserves_the_example(self, tmp_path):
        store, source, _, path, _ = _stored(tmp_path)
        destination = path.parent.with_name("relocated")
        path.parent.rename(destination)
        path.parent.symlink_to(destination, target_is_directory=True)
        reference = (destination / path.name).relative_to(store.root).as_posix()
        before = {p.name: p.read_bytes() for p in destination.iterdir()}

        store.replace_source(str(source), _sha(source.read_bytes()), [reference], True)

        assert {p.name: p.read_bytes() for p in destination.iterdir()} == before
        current = inventory.Inventory(store.root).sources[str(source)]["records"]
        assert set(current) == {reference}

    @pytest.mark.parametrize("operation", ["record", "replace", "selected", "refresh"])
    def test_external_references_are_rejected_without_reading_or_deleting_foreign_output(
        self, tmp_path, operation
    ):
        store, source, _, _, _ = _stored(tmp_path)
        outside = tmp_path / "outside"
        outside.mkdir()
        evidence = outside / constants.BLOCK_INFO_FILENAME
        evidence.write_bytes(b"external record must remain untouched")
        before = store.path.read_bytes()
        with pytest.raises(ValueError, match="escapes"):
            if operation == "record":
                store.record(str(evidence), str(source))
            elif operation == "replace":
                store.replace_source(
                    str(source), _sha(source.read_bytes()), [str(evidence)], True
                )
            elif operation == "selected":
                store.selected_sources({str(source): [str(evidence)]})
            else:
                ep.ProjectsList(
                    records={str(source): [str(evidence)]}
                ).refresh_inventory(str(store.root))

        assert evidence.read_bytes() == b"external record must remain untouched"
        assert store.path.read_bytes() == before

    @pytest.mark.parametrize("damage", ["missing", "foreign"])
    def test_record_capture_requires_actual_expected_source_ownership(
        self, tmp_path, damage
    ):
        store, source, reference, path, block = _stored(tmp_path)
        if damage == "missing":
            path.unlink()
        else:
            block.rst_file = str(tmp_path / "foreign.rst")
            block.to_json_file(str(path))

        with pytest.raises(ValueError, match="source does not match"):
            store.record(reference, str(source))

    def test_unreadable_legacy_ownership_is_preserved_without_adopting_foreign_records(
        self, tmp_path
    ):
        store, source, _, path, _ = _stored(tmp_path, legacy=True)
        foreign_source = tmp_path / "foreign.rst"
        _, foreign_path, _ = _write_record(store.root, foreign_source, ordinal=1)
        foreign_bytes = foreign_path.read_bytes()
        original = path.read_bytes()
        store = legacy_store(store, [source])
        source.write_text("No supported code.\n")
        path.chmod(0)
        try:
            store.replace_source(str(source), _sha(source.read_bytes()), [], True)
        finally:
            path.chmod(0o600)

        assert path.read_bytes() == original
        assert foreign_path.read_bytes() == foreign_bytes
        assert store.sources[str(source)]["records"] == {}

    def test_obsolete_reference_redirected_outside_root_is_preserved_and_reported(
        self, tmp_path
    ):
        store, source, _, path, _ = _stored(tmp_path)
        outside = tmp_path / "outside"
        path.parent.rename(outside)
        path.parent.symlink_to(outside, target_is_directory=True)
        before = {p: p.read_bytes() for p in outside.iterdir() if p.is_file()}
        with pytest.raises(ValueError, match="escapes"):
            store.replace_source(str(source), _sha(source.read_bytes()), [], True)

        assert {p: p.read_bytes() for p in before} == before

    @pytest.mark.parametrize("damage", ["missing", "modified", "unreadable"])
    def test_partial_merge_omits_unverified_unselected_rows_and_deduplicates_target(
        self, tmp_path, damage
    ):
        store, source, first, path, _ = _stored(tmp_path)
        second, _, _ = _write_record(store.root, source, ordinal=1)
        store.replace_source(
            str(source), _sha(source.read_bytes()), [first, second], True
        )
        if damage == "missing":
            path.unlink()
        elif damage == "modified":
            path.write_bytes(path.read_bytes() + b"\n")
        else:
            path.chmod(0)

        try:
            store.replace_source(
                str(source),
                _sha(source.read_bytes()),
                [second, second],
                False,
                partial=True,
            )

            assert set(store.sources[str(source)]["records"]) == {second}
        finally:
            if damage == "unreadable":
                path.chmod(0o600)


# ---------------------------------------------------------------------------
# Recording actual checking results
# ---------------------------------------------------------------------------

class TestRecordedChecking:
    @pytest.mark.parametrize("difference", [None, "fingerprint", "status"])
    def test_reuse_takes_its_timestamp_from_matching_catalog_evidence(
        self, tmp_path, difference
    ):
        store, source, reference, path, block, saved = _published(tmp_path)
        result = checks.BlockCheck(
            block.text_hash, block.text_hash_short, timestamp=saved["timestamp"] + 100,
            fingerprint=saved["fingerprint"], status_ok=saved["status_ok"],
        )
        inventory.record_check(str(path), result, result.fingerprint)
        if difference == "fingerprint":
            result.fingerprint = _sha(b"different checking inputs")
        elif difference == "status":
            result.status_ok = not saved["status_ok"]

        inventory.record_check(str(path), result, result.fingerprint, reused=True)

        summary = inventory.Inventory(store.root).sources[str(source)]["records"][reference]["check"]
        if difference is None:
            assert summary["timestamp"] == saved["timestamp"]
            assert summary["last_successful"] == {
                "timestamp": saved["timestamp"], "fingerprint": saved["fingerprint"],
            }
        else:
            assert summary is None
        assert store.catalog.result(reference) == saved

    @pytest.mark.parametrize(
        "prior", ["none", "matching", "different", "status", "missing_identity"]
    )
    def test_reused_result_without_saved_time_requires_matching_prior_evidence(
        self, tmp_path, prior
    ):
        store, source, reference, path, block = _stored(tmp_path)
        previous = (
            None
            if prior == "none"
            else {
                "timestamp": 123.0,
                "fingerprint": "2" * 128 if prior == "different" else "1" * 128,
                "status_ok": prior != "status",
                "last_successful": None,
            }
        )
        if prior == "missing_identity":
            assert previous is not None

            previous.pop("fingerprint")

        result = checks.BlockCheck(
            block.text_hash,
            block.text_hash_short,
            timestamp=999.0,
            status_ok=True,
            fingerprint="1" * 128,
        )
        token = store.catalog.token(reference)

        assert token is not None

        store.catalog.publish(reference, vars(result), token, result.fingerprint)
        store = inventory.Inventory(store.root)
        store.sources[str(source)]["records"][reference]["check"] = previous
        store.save()

        assert (
            inventory.Inventory(store.root).sources[str(source)]["records"][reference][
                "check"
            ]
            == previous
        )

        before = store.path.read_bytes()
        serialized = store.catalog.result(reference)

        assert serialized is not None

        serialized.pop("timestamp")
        replace_result_payload(store.catalog, reference, serialized)
        missing_time = store.catalog.result(reference)

        assert missing_time is not None
        assert "timestamp" not in missing_time

        inventory.record_check(str(path), result, result.fingerprint, reused=True)
        current = inventory.Inventory(store.root).sources[str(source)]["records"][
            reference
        ]["check"]
        if prior == "matching":
            assert current == previous
            assert store.path.read_bytes() == before
        else:
            assert (
                current is None
            ), "unknown prior identity/time must not become fresh successful evidence"

    def test_nearest_cache_only_state_does_not_mask_other_sources_owning_inventory(
        self, tmp_path
    ):
        store, source, first, _, _ = _stored(tmp_path)
        other = tmp_path / "other.rst"
        other.write_text("Other source")
        second, path, block = _write_record(store.root, other, project="Other")
        store.replace_source(str(other), _sha(other.read_bytes()), [second], True)
        (path.parent / ".rst_pipeline").mkdir()
        result = checks.BlockCheck(
            block.text_hash,
            block.text_hash_short,
            timestamp=123.0,
            status_ok=True,
            fingerprint="1" * 128,
        )
        inventory.record_check(str(path), result, result.fingerprint)
        loaded = inventory.Inventory(store.root)

        assert loaded.sources[str(source)]["records"][first]["check"] is None
        assert (
            loaded.sources[str(other)]["records"][second]["check"]["timestamp"] == 123.0
        )

    def test_real_result_identity_and_time_preserved_with_historical_success(
        self, tmp_path
    ):
        store, source, reference, path, block = _stored(tmp_path)
        result = checks.BlockCheck(
            block.text_hash,
            block.text_hash_short,
            timestamp=123.5,
            status_ok=True,
            fingerprint="1" * 128,
        )
        inventory.record_check(str(path), result, result.fingerprint)
        saved = inventory.Inventory(store.root).sources[str(source)]["records"][
            reference
        ]["check"]

        assert saved == {
            "timestamp": 123.5,
            "fingerprint": "1" * 128,
            "status_ok": True,
            "last_successful": {"timestamp": 123.5, "fingerprint": "1" * 128},
        }

        unchanged = store.path.read_bytes()
        inventory.record_check(str(path), result, result.fingerprint)

        assert store.path.read_bytes() == unchanged

        result.status_ok, result.timestamp, result.fingerprint = False, 200.0, "2" * 128
        inventory.record_check(str(path), result, result.fingerprint)
        failure = inventory.Inventory(store.root).sources[str(source)]["records"][
            reference
        ]["check"]

        assert failure["status_ok"] is False
        assert failure["timestamp"] == 200.0
        assert failure["fingerprint"] == "2" * 128
        assert failure["last_successful"] == saved["last_successful"]

    @pytest.mark.parametrize("change", ["content", "provenance"])
    def test_incompatible_extraction_clears_check_summary(self, tmp_path, change):
        store, source, reference, path, block = _stored(tmp_path)
        result = checks.BlockCheck(
            block.text_hash,
            block.text_hash_short,
            timestamp=123.0,
            status_ok=True,
            fingerprint="1" * 128,
        )
        inventory.record_check(str(path), result, result.fingerprint)
        store = inventory.Inventory(store.root)
        if change == "content":
            (path.parent / SOURCE_NAME).write_text("int main(void) { return 1; }\n")
        else:
            block.extraction = {"key": "different extraction"}
            block.to_json_file(str(path))

        store.replace_source(str(source), _sha(source.read_bytes()), [reference], True)

        assert store.sources[str(source)]["records"][reference]["check"] is None

    @pytest.mark.parametrize("damage", ["metadata", "fingerprint", "status"])
    def test_inconsistent_check_cannot_be_recorded_as_success(self, tmp_path, damage):
        store, _, _, path, block = _stored(tmp_path)
        before = store.path.read_bytes()
        result = checks.BlockCheck(
            block.text_hash, block.text_hash_short, status_ok=True, fingerprint="1" * 128
        )
        if damage == "metadata":
            path.write_text(path.read_text() + "\n")
        elif damage == "fingerprint":
            result.fingerprint = "2" * 128
        else:
            result.status_ok = None

        with pytest.raises(ValueError):
            inventory.record_check(str(path), result, "1" * 128)

        assert store.path.read_bytes() == before

    def test_legacy_or_uninventoried_result_does_not_create_success(self, tmp_path):
        _, path, block = _write_record(tmp_path / "legacy", tmp_path / LESSON_NAME)
        result = checks.BlockCheck(
            block.text_hash, block.text_hash_short, status_ok=True, fingerprint=None
        )
        inventory.record_check(str(path), result, None)

        assert not (tmp_path / "legacy" / ".rst_pipeline").exists()

        store = inventory.Inventory(tmp_path / "legacy")
        store.save()

        assert (
            store.catalog.records()[path.relative_to(store.root).as_posix()]["record"][
                "check"
            ]
            is None
        )

        _, unowned, block = _write_record(
            store.root, tmp_path / "unowned.rst", project="Unowned"
        )
        result = checks.BlockCheck(
            block.text_hash, block.text_hash_short, status_ok=True, fingerprint=None
        )
        before = store.path.read_bytes()
        canonical = copy.deepcopy(store.catalog.sources()[0])
        inventory.record_check(str(unowned), result, None)

        assert store.path.read_bytes() == before
        assert store.catalog.sources()[0] == canonical
        assert unowned.relative_to(store.root).as_posix() not in store.catalog.records()

        legacy = legacy_store(inventory.Inventory(store.root))
        owned = legacy.sources[str(tmp_path / LESSON_NAME)]["records"]
        assert path.relative_to(legacy.root).as_posix() in owned
        before = (legacy.path.read_bytes(), legacy.path.stat().st_mtime_ns)
        inventory.record_check(str(unowned), result, None)

        assert (legacy.path.read_bytes(), legacy.path.stat().st_mtime_ns) == before
        assert not legacy.catalog.exists


# ---------------------------------------------------------------------------
# Checking selections with saved input evidence
# ---------------------------------------------------------------------------

class TestEnrichedSelection:
    def test_refresh_of_projects_only_selection_is_a_noop(self, tmp_path):
        legacy = ep.ProjectsList({PROJECT_NAME: True})
        before = copy.deepcopy(vars(legacy))
        legacy.refresh_inventory(str(tmp_path))

        assert vars(legacy) == before
        assert not (tmp_path / ".rst_pipeline").exists()

    def test_refresh_normalizes_deduplicates_and_uses_selected_projects_only(
        self, tmp_path
    ):
        store, source, reference, path, _ = _stored(tmp_path)
        selection = ep.ProjectsList(
            {"Stale": True}, records={str(source): [reference, str(path)]}
        )
        selection.refresh_inventory(str(store.root))

        assert selection.records == {str(source): [reference]}
        assert selection.projects == {PROJECT_NAME: True}
        assert selection.sources == store.sources

        saved = store.root / "selection.json"
        selection.to_json_file(str(saved))
        loaded = ep.ProjectsList.from_json_file(str(saved))

        assert loaded is not None
        assert loaded.sources == selection.sources
        assert check_projects.get_projects(str(store.root), str(saved))[PROJECT_NAME][
            0
        ][1] == str(path)

    @pytest.mark.parametrize(
        "damage", ["source_keys", "record_keys", "no_records", "project_values"]
    )
    def test_mismatched_enriched_selection_is_rejected(self, tmp_path, damage):
        store, source, reference, _, _ = _stored(tmp_path)
        records = {str(source): [reference]}
        sources = copy.deepcopy(store.sources)
        projects: dict[str, Any] = {PROJECT_NAME: True}
        if damage == "source_keys":
            records = {str(tmp_path / "other.rst"): [reference]}
        elif damage == "record_keys":
            records[str(source)] = []
        elif damage == "no_records":
            records = None
        else:
            projects[PROJECT_NAME] = 1

        with pytest.raises(ValueError):
            ep.ProjectsList(projects, records, sources)

    @pytest.mark.parametrize("jobs", [1, 2])
    def test_valid_enriched_empty_selection_does_not_refresh_or_write_inventory(
        self, tmp_path, monkeypatch, capsys, jobs
    ):
        path = tmp_path / "selection.json"
        ep.ProjectsList(records={}, sources={}).to_json_file(str(path))
        before = path.read_bytes()
        store = inventory.Inventory(tmp_path)
        store.invalidate_source(str(tmp_path / "retained.rst"))
        state_before = store.path.read_bytes()
        monkeypatch.setattr(
            inventory.Inventory,
            "save",
            lambda *args: pytest.fail("empty selection must not write inventory"),
        )
        monkeypatch.setattr(
            inventory.Inventory,
            "selected_sources",
            lambda *args: pytest.fail("empty selection must not refresh inventory"),
        )

        monkeypatch.setattr(
            check_projects, "ProcessPoolExecutor",
            lambda **kwargs: pytest.fail("empty selection started a worker pool"),
        )
        monkeypatch.setattr(
            catalog.Catalog, "refresh_inventory_export",
            lambda self: pytest.fail("empty selection refreshed the inventory export"),
        )

        assert check_projects.check_projects(str(tmp_path), str(path), jobs=jobs) is False
        assert capsys.readouterr() == ("", "")
        assert path.read_bytes() == before
        assert store.path.read_bytes() == state_before


# ---------------------------------------------------------------------------
# Retaining source records for later cleanup
# ---------------------------------------------------------------------------

class TestRetainedOwnership:
    @pytest.mark.parametrize("legacy", [False, True])
    def test_repeated_invalidation_and_partial_updates_keep_only_cleanup_authority(
        self, tmp_path, legacy
    ):
        store, source, reference, path, block = _stored(tmp_path, legacy=legacy)
        result = checks.BlockCheck(
            block.text_hash,
            block.text_hash_short,
            timestamp=123.0,
            status_ok=False,
            fingerprint="1" * 128,
        )
        inventory.record_check(str(path), result, result.fingerprint)
        store = inventory.Inventory(store.root)
        owner = {
            "block": {
                "rst_file": str(source),
                "project": PROJECT_NAME,
                "line_start": 4,
                "line_end": 10,
                "accumulated_text_hash": block.accumulated_text_hash,
                "accumulated_text_hash_short": block.accumulated_text_hash_short,
            }
        }
        if not legacy:
            owner["block"]["effective_sources"] = {SOURCE_NAME: _sha((path.parent / SOURCE_NAME).read_bytes())}
        evidence = {p: p.read_bytes() for p in path.parent.iterdir() if p.is_file()}
        if legacy:
            store = legacy_store(store, [source])

        for _ in range(2):
            store.invalidate_source(str(source))

            assert store.sources[str(source)] == {
                "source_hash": None,
                "complete": False,
                "records": {},
                "projects": {},
                "retained_records": {reference: owner},
            }

        for contents in (source.read_bytes(), b"Changed bytes", b"Changed bytes"):
            store.replace_source(str(source), _sha(contents), [], False, partial=True)
            entry = inventory.Inventory(store.root).sources[str(source)]

            assert entry["records"] == {}
            assert entry["projects"] == {}
            assert entry["retained_records"] == {reference: owner}
            assert entry["complete"] is False

        assert {p: p.read_bytes() for p in evidence} == evidence

        store.replace_source(str(source), _sha(b"No code"), [], True)

        assert not path.parent.exists()
        assert store.sources[str(source)] == {
            "source_hash": _sha(b"No code"),
            "complete": True,
            "records": {},
            "projects": {},
        }

    @pytest.mark.parametrize(
        "path,value",
        [
            pytest.param(("retained_records",), [], id="mapping"),
            pytest.param(("retained_records", SCHEMA_REFERENCE), [], id="record"),
            pytest.param(
                ("retained_records", SCHEMA_REFERENCE, "block"), [], id="block"
            ),
            pytest.param(
                ("retained_records", SCHEMA_REFERENCE, "block", "rst_file"),
                "/foreign.rst",
                id="source",
            ),
            pytest.param(
                ("retained_records", SCHEMA_REFERENCE, "block", "project"),
                "",
                id="project",
            ),
            pytest.param(
                ("retained_records", SCHEMA_REFERENCE, "block", "line_start"),
                False,
                id="line-type",
            ),
            pytest.param(
                ("retained_records", SCHEMA_REFERENCE, "block", "line_end"),
                4,
                id="line-order",
            ),
            pytest.param(
                ("retained_records", SCHEMA_REFERENCE, "block", "occurrence_id"),
                "a" * 64,
                id="removed-identity",
            ),
        ],
    )
    def test_malformed_cleanup_authority_is_rejected(self, tmp_path, path, value):
        source = tmp_path / LESSON_NAME
        sources = retained_sources(source)
        replace_field(sources[str(source)], path, value)

        with pytest.raises((ValueError, TypeError)):
            inventory.validate_sources(sources)

    def test_fixed_retained_owner_fixture_is_valid(self, tmp_path):
        sources = retained_sources(tmp_path / LESSON_NAME)

        assert inventory.validate_sources(sources) is sources

    @pytest.mark.parametrize(
        "reference",
        [
            "/absolute/block_info.json",
            "projects/../Example/a/block_info.json",
            "projects/Example/a/result.json",
            "projects/Foreign/a/block_info.json",
        ],
        ids=["absolute", "escape", "filename", "project-path"],
    )
    def test_invalid_retained_reference_is_rejected(self, tmp_path, reference):
        source = tmp_path / LESSON_NAME
        sources = retained_sources(source)
        owners = sources[str(source)]["retained_records"]
        owners[reference] = owners.pop(SCHEMA_REFERENCE)

        with pytest.raises(ValueError):
            inventory.validate_sources(sources)

    def test_complete_source_cannot_retain_obsolete_ownership(self, tmp_path):
        source = tmp_path / LESSON_NAME
        sources = retained_sources(source)
        sources[str(source)].update(complete=True, source_hash="1" * 128)

        with pytest.raises(ValueError):
            inventory.validate_sources(sources)

    def test_current_and_retained_references_cannot_overlap(self, tmp_path):
        source = tmp_path / LESSON_NAME
        sources = retained_sources(source)
        current = schema_sources(source)[str(source)]
        sources[str(source)].update(
            records=current["records"], projects=current["projects"]
        )

        with pytest.raises(ValueError):
            inventory.validate_sources(sources)

    @pytest.mark.parametrize(
        "foreign", ["source", "project", "public_hash", "complete_hash"]
    )
    def test_retained_ownership_cannot_delete_a_reassigned_foreign_record(
        self, tmp_path, foreign
    ):
        store, source, _, path, block = _stored(
            tmp_path, legacy=foreign == "legacy_range"
        )
        store.invalidate_source(str(source))
        if foreign == "source":
            block.rst_file = str(tmp_path / "foreign.rst")
        elif foreign == "project":
            block.project = "Foreign"
        elif foreign == "complete_hash":
            block.accumulated_text_hash = "b" * 128
        elif foreign == "public_hash":
            block.accumulated_text_hash_short = "b" * 32
        else:
            block.line_start += 1

        block.to_json_file(str(path))
        before = {p: p.read_bytes() for p in path.parent.iterdir() if p.is_file()}
        store.replace_source(str(source), _sha(b"Empty source"), [], True)

        assert {p: p.read_bytes() for p in before} == before
        assert store.sources[str(source)]["records"] == {}
        assert "retained_records" not in store.sources[str(source)]

    def test_legacy_selection_adoption_retains_unselected_ownership_without_promoting_it(
        self, tmp_path
    ):
        store, source, selected, _, _ = _stored(tmp_path, legacy=True)
        retained, retained_path, _ = _write_record(
            store.root, source, project="Obsolete", legacy=True
        )
        before = retained_path.read_bytes()
        store = legacy_store(store, [source])
        selected_sources = store.selected_sources({str(source): [selected]})
        entry = inventory.Inventory(store.root).sources[str(source)]

        assert entry["complete"] is False
        assert set(entry["records"]) == {selected}
        assert set(entry["retained_records"]) == {retained}
        assert set(entry["retained_records"][retained]) == {"block"}
        assert set(entry["retained_records"][retained]["block"]) == {
            "rst_file",
            "project",
            "line_start",
            "line_end",
            "accumulated_text_hash",
            "accumulated_text_hash_short",
        }
        assert set(selected_sources[str(source)]["records"]) == {selected}
        assert "retained_records" not in selected_sources[str(source)]
        assert retained_path.read_bytes() == before

        store.invalidate_source(str(source))
        store.replace_source(str(source), _sha(b"No code"), [], True)

        assert not retained_path.parent.exists()


# ---------------------------------------------------------------------------
# Resolving aliases in selections
# ---------------------------------------------------------------------------

class TestAliasedEnrichedSelection:
    @pytest.mark.parametrize(
        "shape", ["canonical", "records_only", "enriched_alias", "duplicates"]
    )
    def test_accepted_alias_spelling_looks_up_its_row_but_discovers_one_real_record(
        self, tmp_path, shape
    ):
        store, source, reference, path, _ = _stored(tmp_path)
        alias_directory = path.parent.parent / "alias"
        alias_directory.symlink_to(path.parent, target_is_directory=True)
        alias = (alias_directory / path.name).relative_to(store.root).as_posix()
        references = [reference] if shape == "canonical" else [alias]
        if shape == "duplicates":
            references = [reference, alias, alias]

        sources = None
        if shape != "records_only":
            entry = copy.deepcopy(store.sources[str(source)])
            row = entry["records"][reference]
            entry["records"] = {spelling: copy.deepcopy(row) for spelling in references}
            entry["projects"] = inventory.project_fingerprints(entry["records"])
            sources = {str(source): entry}

        selection = store.root / SELECTION_NAME
        ep.ProjectsList(
            {PROJECT_NAME: True}, {str(source): references}, sources
        ).to_json_file(str(selection))
        before = selection.read_bytes()
        skipped = []
        found = check_projects.get_projects(str(store.root), str(selection), skipped)

        assert skipped == []
        assert set(found) == {PROJECT_NAME}
        assert len(found[PROJECT_NAME]) == 1
        assert found[PROJECT_NAME][0][1] == str(path)
        assert selection.read_bytes() == before

    def test_conflicting_enriched_alias_rows_report_error_without_overwriting_selection(
        self, tmp_path, capsys
    ):
        store, source, reference, path, _ = _stored(tmp_path)
        alias_directory = path.parent.parent / "alias"
        alias_directory.symlink_to(path.parent, target_is_directory=True)
        alias = (alias_directory / path.name).relative_to(store.root).as_posix()
        sources = copy.deepcopy(store.sources)
        entry = sources[str(source)]
        entry["records"][alias] = copy.deepcopy(entry["records"][reference])
        entry["records"][alias]["metadata_hash"] = "0" * 128
        entry["projects"] = inventory.project_fingerprints(entry["records"])
        selection = store.root / SELECTION_NAME
        ep.ProjectsList(
            {PROJECT_NAME: True}, {str(source): [reference, alias]}, sources
        ).to_json_file(str(selection))
        before = selection.read_bytes()
        skipped = []
        found = check_projects.get_projects(str(store.root), str(selection), skipped)

        assert skipped == [alias]
        assert "conflicting enriched metadata" in capsys.readouterr().out
        assert len(found[PROJECT_NAME]) == 1
        assert found[PROJECT_NAME][0][1] == str(path)
        assert selection.read_bytes() == before

    def test_accepted_alias_shape_still_rejects_a_target_outside_build_root(
        self, tmp_path, capsys
    ):
        store, source, reference, path, _ = _stored(tmp_path)
        outside = tmp_path / "outside"
        shutil.copytree(path.parent, outside)
        alias_directory = path.parent.parent / "alias"
        alias_directory.symlink_to(outside, target_is_directory=True)
        alias = (alias_directory / path.name).relative_to(store.root).as_posix()
        entry = copy.deepcopy(store.sources[str(source)])
        entry["records"] = {alias: entry["records"][reference]}
        entry["projects"] = inventory.project_fingerprints(entry["records"])
        selection = store.root / SELECTION_NAME
        ep.ProjectsList(
            {PROJECT_NAME: True}, {str(source): [alias]}, {str(source): entry}
        ).to_json_file(str(selection))
        before = selection.read_bytes()
        foreign_bytes = {p: p.read_bytes() for p in outside.iterdir() if p.is_file()}
        skipped = []

        assert (
            check_projects.get_projects(str(store.root), str(selection), skipped) == {}
        )
        assert skipped == [alias]
        assert "escapes build directory" in capsys.readouterr().out
        assert selection.read_bytes() == before
        assert {p: p.read_bytes() for p in foreign_bytes} == foreign_bytes
