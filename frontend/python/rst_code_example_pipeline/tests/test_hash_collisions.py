"""Actual bodies and effective sources remain distinct under public hash collisions."""

import copy
import json
from types import SimpleNamespace

import pytest

from rst_code_example_pipeline import (
    blocks,
    catalog,
    constants,
    extraction_cache,
    identities,
)
from rst_code_example_pipeline import extract_projects as ep
from .hash_collision_helpers import (
    ContextIdentity,
    ChoppedIdentity,
    SHORT_HASH,
    LONG_HASH,
    VALUES_NAME,
    ADA_NAME,
    HISTORY,
    UNRELATED_PROJECT,
    block as _block,
    write_record as _write,
    sha as _sha,
    text_hash as _text_hash,
    body,
    fixture_body,
    collision_environment,
    run,
    extract,
    file_state,
    warm_check,
    check_body,
)
from .identity_helpers import (
    LESSON_NAME,
    PROJECT_NAME,
    RUN_LOG_NAME,
    SELECTION_NAME,
    section,
)
from .inventory_helpers import BUILD_NAME
from .toolchain_fixtures import delegating_chopper
from .process_support.startup.collision_hashes import public_hashes


@pytest.fixture
def colliding_public_hashes(monkeypatch):
    """Force stored digest values while preserving actual-text recomputation."""
    facade = public_hashes(SHORT_HASH, LONG_HASH)
    monkeypatch.setattr(blocks, "hashlib", facade)
    return facade


# ---------------------------------------------------------------------------
# Looking up bodies when public hashes collide
# ---------------------------------------------------------------------------

class TestIndependentBodyLookup:
    def test_real_metadata_text_overrides_valid_forged_provenance(
        self, tmp_path, colliding_public_hashes
    ):
        root, source = tmp_path / BUILD_NAME, tmp_path / LESSON_NAME
        old = body()
        new = old.replace("return 0", "return 1")
        block = _block(source, old)
        forged_inputs = extraction_cache.inputs(block)

        assert forged_inputs is not None

        forged_inputs["text_hash"] = _text_hash(new)
        block.extraction = {
            "inputs": forged_inputs,
            "key": _sha(json.dumps(forged_inputs, sort_keys=True)),
        }
        directory = _write(root, block)
        loaded = blocks.CodeBlock.from_json_file(
            str(directory / constants.BLOCK_INFO_FILENAME)
        )

        assert loaded is not None
        assert loaded.text == old
        assert loaded.extraction == block.extraction
        assert (loaded.accumulated_text_hash_short, loaded.text_hash) == (SHORT_HASH, LONG_HASH)
        assert _text_hash(old) != _text_hash(new)
        assert isinstance(block.project, str)
        assert block.project == PROJECT_NAME

        args = (root, block.project, str(source), 5, SHORT_HASH)

        assert identities.find_block_directory(*args) == directory
        assert identities.find_block_directory(*args, text_hash=None) == directory
        assert (
            identities.find_block_directory(*args, text_hash=_text_hash(old)) == directory
        )
        assert identities.find_block_directory(*args, text_hash=_text_hash(new)) is None

    def test_body_filter_precedes_uniqueness_and_equal_body_duplicates_remain_ambiguous(
        self, tmp_path, colliding_public_hashes
    ):
        source, root = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        old = _block(source, body())
        new = _block(source, old.text.replace("return 0", "return 1"))

        assert old.text_hash == new.text_hash == LONG_HASH
        assert old.accumulated_text_hash_short == new.accumulated_text_hash_short == SHORT_HASH

        new.accumulated_text_hash_short = "b" * 32
        first, second = _write(root, old), _write(root, new)
        args = (root, PROJECT_NAME, str(source), 5, None)

        assert identities.find_block_directory(*args) is None
        assert (
            identities.find_block_directory(*args, text_hash=_text_hash(old.text)) == first
        )
        assert (
            identities.find_block_directory(*args, text_hash=_text_hash(new.text)) == second
        )

        duplicate = copy.deepcopy(old)
        duplicate.accumulated_text_hash_short = "c" * 32
        _write(root, duplicate)

        assert (
            identities.find_block_directory(*args, text_hash=_text_hash(old.text)) is None
        )
        assert (
            identities.find_block_directory(*args, text_hash=_text_hash(new.text)) == second
        )

    @pytest.mark.parametrize("text", [None, 17, ["not", "a body"]])
    def test_nonstring_metadata_is_not_evidence_of_the_current_body(
        self, tmp_path, colliding_public_hashes, text
    ):
        source, root = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        block = _block(source, body())
        directory = _write(root, block)
        metadata = directory / constants.BLOCK_INFO_FILENAME
        value = json.loads(metadata.read_text())
        value["text"] = text
        metadata.write_text(json.dumps(value))
        loaded = blocks.CodeBlock.from_json_file(str(metadata))

        assert loaded is not None
        assert loaded.text == text

        args = (root, PROJECT_NAME, str(source), 5, SHORT_HASH)

        assert identities.find_block_directory(*args) == directory
        assert (
            identities.find_block_directory(*args, text_hash=_text_hash(str(text))) is None
        )

    def test_old_custom_subtree_position_and_new_seventh_argument(
        self, tmp_path, colliding_public_hashes
    ):
        source, root = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        block = _block(source, body(), project="One.Two")
        directory = _write(root, block, subtree="custom")
        args = (root, "One.Two", str(source), 5, SHORT_HASH, "custom")

        assert identities.find_block_directory(*args) == directory
        assert identities.find_block_directory(*args, _text_hash(block.text)) == directory
        assert identities.find_block_directory(*args, "0" * 128) is None
        assert (
            identities.find_block_directory(
                root, "One.Two", str(source), 3, SHORT_HASH, "custom", _text_hash(block.text)
            )
            is None
        )


# ---------------------------------------------------------------------------
# Distinguishing source contributions beyond public hashes
# ---------------------------------------------------------------------------

class TestIndependentContributionIdentity:
    def test_same_occurrence_body_edit_cannot_load_the_old_own_sources(
        self, tmp_path, colliding_public_hashes
    ):
        source = tmp_path / LESSON_NAME
        old = _block(
            source,
            fixture_body("values.h.in", value=1),
            classes=["c-nocheck"],
            buttons=["no"],
        )
        new = copy.deepcopy(old)
        new.text = old.text.replace("VALUE 1", "VALUE 2")

        assert (old.accumulated_text_hash_short, old.text_hash) == (
            new.accumulated_text_hash_short,
            new.text_hash,
        )
        assert _text_hash(old.text) != _text_hash(new.text)

        cache = extraction_cache.SourceCache(tmp_path / BUILD_NAME)
        calls = []

        def expand(block):
            calls.append(block.text)
            return ep.manual_chop(block.text.splitlines())

        first = cache.prepare(old, lambda: expand(old))
        cache.publish(first)
        warm = cache.prepare(
            old, lambda: pytest.fail("unchanged contribution was expanded")
        )

        assert warm.reused
        assert warm.key == first.key

        changed = cache.prepare(new, lambda: expand(new))

        assert calls == [old.text, new.text]
        assert not changed.reused
        assert changed.key != first.key
        assert [
            (resource.basename, resource.content) for resource in changed.sources
        ] == [("values.h", "#define VALUE 2")]

        cache.publish(changed)
        retained = cache.prepare(
            old, lambda: pytest.fail("the old distinct contribution disappeared")
        )
        current = cache.prepare(
            new, lambda: pytest.fail("the new contribution was not reusable")
        )

        assert retained.sources[0].content == "#define VALUE 1"
        assert current.sources[0].content == "#define VALUE 2"


# ---------------------------------------------------------------------------
# Extracting and checking colliding bodies with installed tools
# ---------------------------------------------------------------------------

@pytest.fixture(scope="module")
def checked_body_history(tmp_path_factory):
    root = tmp_path_factory.mktemp("collision-history")
    environment, counter = collision_environment(root, count_compiler=True)

    assert counter is not None

    source, other, build = root / LESSON_NAME, root / "unrelated.rst", root / BUILD_NAME
    selection = build / SELECTION_NAME
    other.write_text(section(body(status=1), project=UNRELATED_PROJECT))
    other_path, _ = extract(environment, other, build, selection)[0]
    failed = run(environment, "check-code", "--extracted_projects", selection, cwd=root)

    assert failed.returncode == 1, failed.stdout + failed.stderr

    reference = other_path.relative_to(build).as_posix()

    def unrelated_state():
        store = catalog.Catalog(build)
        return (
            store.sources([str(other)]),
            store.result(reference),
            file_state(other_path.parent),
        )

    before = unrelated_state()
    stages, unrelated_after = [], []
    for marker, status in HISTORY:
        stage = check_body(
            environment, source, build, selection, counter, marker, status
        )
        warm_check(
            environment, source, build, selection, stage.path, stage.raw, counter
        )
        stages.append(stage)
        unrelated_after.append(unrelated_state())

    return SimpleNamespace(
        stages=stages, unrelated_before=before, unrelated_after=unrelated_after
    )


@pytest.mark.toolchain
class TestInstalledCollisionHistories:
    def test_edited_bodies_change_complete_references_and_effective_identity(
        self, checked_body_history
    ):
        stages = checked_body_history.stages
        first = stages[0]
        for stage in stages:
            assert stage.block.text_hash == LONG_HASH
            assert stage.block.accumulated_text_hash_short != SHORT_HASH
            assert stage.path.parent.name == stage.block.accumulated_text_hash_short
            assert "source_index" not in stage.record
            assert stage.marker in stage.source
            assert stage.block.extraction is not None
            assert stage.record["text_hash"] == _text_hash(stage.block.text)
            assert stage.record["check"]["timestamp"] == stage.raw["timestamp"]

        assert len({stage.path for stage in stages}) == len(stages)
        assert len({stage.block.accumulated_text_hash_short for stage in stages}) == len(stages)
        assert len({stage.block.extraction["key"] for stage in stages}) == len(stages)
        assert len({stage.record["fingerprint"] for stage in stages}) == len(stages)
        assert len({stage.raw["fingerprint"] for stage in stages}) == len(stages)

        timestamps = [stage.raw["timestamp"] for stage in stages]

        assert timestamps == sorted(set(timestamps))

    def test_each_body_reaches_real_compiler_and_records_its_actual_outcome(
        self, checked_body_history
    ):
        for stage in checked_body_history.stages:
            assert len(stage.compiler_after) > len(stage.compiler_before)
            assert stage.raw["status_ok"] is stage.expected_status
            assert stage.raw["checks"]["BUILD"]["returncode"] == 0
            assert stage.raw["checks"]["RUN"]["status_ok"] is stage.expected_status
            assert stage.marker + "-result" in stage.output

    def test_checked_and_warm_body_history_preserves_unrelated_failure(
        self, checked_body_history
    ):
        case = checked_body_history

        assert all(current == case.unrelated_before for current in case.unrelated_after)

    def test_preceding_source_edit_changes_execution_while_client_body_and_own_key_stay_fixed(
        self, tmp_path
    ):
        environment, counter = collision_environment(tmp_path, count_compiler=True)

        assert counter is not None

        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        selection = build / SELECTION_NAME
        client = fixture_body("context.c")
        previous = None

        for value in (1, 2):
            declaration = fixture_body("values.h.in", value=value)
            source.write_text(
                section(declaration, button="no_button", classes="c-nocheck")
                + section(client)
            )
            records = extract(environment, source, build, selection)

            assert len(records) == 2

            path, block = next((path, block) for path, block in records if block.run_it)
            reference = path.relative_to(build).as_posix()

            assert block.text_hash == LONG_HASH
            assert path.parent.name == block.accumulated_text_hash_short
            assert block.accumulated_text_hash_short != SHORT_HASH
            assert (path.parent / VALUES_NAME).read_text() == "#define VALUE " + str(
                value
            )

            checked = run(
                environment,
                "check-code",
                "--extracted_projects",
                selection,
                "--verbose",
                cwd=tmp_path,
            )

            assert checked.returncode == (0 if value == 1 else 1), (
                checked.stdout + checked.stderr
            )
            assert "already checked" not in checked.stdout

            raw = catalog.Catalog(build).result(reference)

            assert raw is not None
            assert raw["status_ok"] is (value == 1)
            assert "context-" + str(value) in (path.parent / RUN_LOG_NAME).read_text()
            assert block.extraction is not None

            current = ContextIdentity(
                path,
                block.accumulated_text_hash_short,
                block.text,
                block.extraction["key"],
                block.effective_sources,
                raw["fingerprint"],
                raw["timestamp"],
            )

            if previous is not None:
                assert current.path != previous.path
                assert current.public_reference != previous.public_reference
                assert current.body == previous.body
                assert current.contribution_key == previous.contribution_key
                assert current.effective_sources != previous.effective_sources
                assert current.check_fingerprint != previous.check_fingerprint
                assert current.timestamp > previous.timestamp

            previous = current
            warm_check(environment, source, build, selection, path, raw, counter)

    def test_real_ada_chopping_changes_complete_reference_despite_equal_body_hashes(
        self, tmp_path
    ):
        environment, counter = delegating_chopper(tmp_path)
        environment, _ = collision_environment(tmp_path, environment=environment)
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        selection = build / SELECTION_NAME
        previous = None

        for marker in ("first", "later"):
            source.write_text(
                section(
                    fixture_body("output.adb.in", marker=marker),
                    language="ada",
                    main=ADA_NAME,
                )
            )
            calls_before = (
                len(counter.read_text().splitlines()) if counter.exists() else 0
            )
            path, block = extract(environment, source, build, selection)[0]

            assert len(counter.read_text().splitlines()) == calls_before + 1
            assert block.text_hash == LONG_HASH
            assert path.parent.name == block.accumulated_text_hash_short
            assert block.accumulated_text_hash_short != SHORT_HASH
            assert marker in (path.parent / ADA_NAME).read_text()
            assert block.extraction is not None

            current = ChoppedIdentity(
                path, block.accumulated_text_hash_short, block.extraction["key"]
            )

            if previous is not None:
                assert current.path != previous.path
                assert current.public_reference != previous.public_reference
                assert current.contribution_key != previous.contribution_key

            checked = run(
                environment,
                "check-code",
                "--extracted_projects",
                selection,
                cwd=tmp_path,
            )

            assert checked.returncode == 0, checked.stdout + checked.stderr
            assert marker + " Ada output" in (path.parent / RUN_LOG_NAME).read_text()

            raw = catalog.Catalog(build).result(path.relative_to(build).as_posix())

            assert raw is not None
            assert raw["status_ok"] is True

            warm_check(environment, source, build, selection, path, raw, None)
            calls = counter.read_bytes()

            extract(environment, source, build, selection)

            assert counter.read_bytes() == calls

            warm_check(environment, source, build, selection, path, raw, None)
            previous = current
