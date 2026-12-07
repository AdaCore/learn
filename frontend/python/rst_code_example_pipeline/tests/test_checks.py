"""
Unit tests for rst_code_example_pipeline.checks.

Covers:
- CodeCheck construction and defaults
- BlockCheck.__init__ stores fields; checks dict initially empty
- BlockCheck.add_check() accumulates CodeCheck entries
- BlockCheck.to_json_file() + from_json_file() round-trip
- BlockCheck.from_json_file() with nonexistent file → None
- BlockCheck.from_json_file() with explicit filename
- Adversarial: overwrite, empty JSON {}, TypeError on bad args
"""

import json
from pathlib import Path
import time

import pytest

from rst_code_example_pipeline.checks import BlockCheck, CodeCheck

FULL_TEXT_HASH = "example-text-digest"
SHORT_TEXT_HASH = "example-short-digest"
SYNTAX_PHASE = "SYNTAX"
BUILD_PHASE = "BUILD"
RUN_PHASE = "RUN"
RESULT_FILENAME = "saved-checks.json"
DEFAULT_RESULT_FILENAME = "block_checks.json"
RECORD_FIXTURE = Path(__file__).parent / "fixtures" / "checks" / "saved-result.json"


@pytest.fixture
def serialized_result():
    """Use fixed public data so the reader and writer cannot agree on a bug."""
    return json.loads(RECORD_FIXTURE.read_text(encoding="utf-8"))


@pytest.fixture
def result_with_phases(serialized_result):
    result = BlockCheck(
        text_hash=serialized_result["text_hash"],
        text_hash_short=serialized_result["text_hash_short"],
        accumulated_text_hash=serialized_result["accumulated_text_hash"],
        accumulated_text_hash_short=serialized_result["accumulated_text_hash_short"],
        timestamp=serialized_result["timestamp"],
        status_ok=serialized_result["status_ok"],
        fingerprint=serialized_result["fingerprint"],
    )

    # Insert phases out of order: the saved completed-phase list is sorted.
    for phase in (SYNTAX_PHASE, BUILD_PHASE):
        result.add_check(phase, CodeCheck(**serialized_result["checks"][phase]))

    return result


# ---------------------------------------------------------------------------
# T-checks-01: CodeCheck defaults
# ---------------------------------------------------------------------------

class TestCodeCheckDefaults:
    def test_default_version_is_none(self):
        assert CodeCheck().version is None

    def test_default_status_ok_is_none(self):
        assert CodeCheck().status_ok is None

    def test_default_logfile_is_none(self):
        assert CodeCheck().logfile is None

    def test_default_cmdline_is_none(self):
        assert CodeCheck().cmdline is None

    def test_default_returncode_is_none(self):
        assert CodeCheck().returncode is None

    def test_default_timestamp_is_recent_float(self):
        before = time.time()
        check = CodeCheck()
        after = time.time()

        assert isinstance(check.timestamp, float)
        assert before <= check.timestamp <= after

    def test_explicit_timestamp(self):
        recorded_at = 1234567890.0

        check = CodeCheck(timestamp=recorded_at)

        assert check.timestamp == recorded_at

    def test_all_fields_set(self, serialized_result):
        expected = serialized_result["checks"][BUILD_PHASE]

        check = CodeCheck(**expected)

        assert vars(check) == expected


# ---------------------------------------------------------------------------
# T-checks-02: BlockCheck construction
# ---------------------------------------------------------------------------

class TestBlockCheckInit:
    def test_stores_text_hash(self):
        result = BlockCheck(text_hash=FULL_TEXT_HASH, text_hash_short=SHORT_TEXT_HASH)

        assert result.text_hash == FULL_TEXT_HASH

    def test_stores_text_hash_short(self):
        result = BlockCheck(text_hash=FULL_TEXT_HASH, text_hash_short=SHORT_TEXT_HASH)

        assert result.text_hash_short == SHORT_TEXT_HASH

    def test_checks_initially_empty(self):
        result = BlockCheck(text_hash=FULL_TEXT_HASH, text_hash_short=SHORT_TEXT_HASH)

        assert result.checks == {}

    def test_checks_empty_even_when_none_passed(self):
        result = BlockCheck(
            text_hash=FULL_TEXT_HASH,
            text_hash_short=SHORT_TEXT_HASH,
            checks=None,
        )

        assert result.checks == {}

    def test_status_ok_default_none(self):
        result = BlockCheck(text_hash=FULL_TEXT_HASH, text_hash_short=SHORT_TEXT_HASH)

        assert result.status_ok is None

    def test_timestamp_recent(self):
        before = time.time()
        result = BlockCheck(text_hash=FULL_TEXT_HASH, text_hash_short=SHORT_TEXT_HASH)
        after = time.time()

        assert isinstance(result.timestamp, float)
        assert before <= result.timestamp <= after

    def test_explicit_timestamp(self):
        recorded_at = 999.0

        result = BlockCheck(
            text_hash=FULL_TEXT_HASH,
            text_hash_short=SHORT_TEXT_HASH,
            timestamp=recorded_at,
        )

        assert result.timestamp == recorded_at


# ---------------------------------------------------------------------------
# T-checks-03: add_check()
# ---------------------------------------------------------------------------

class TestBlockCheckAddCheck:
    def test_add_single_check(self):
        result = BlockCheck(text_hash=FULL_TEXT_HASH, text_hash_short=SHORT_TEXT_HASH)
        check = CodeCheck(status_ok=True)

        result.add_check(SYNTAX_PHASE, check)

        assert result.checks == {SYNTAX_PHASE: check}
        assert result.checks[SYNTAX_PHASE] is check

    def test_add_multiple_checks(self):
        result = BlockCheck(text_hash=FULL_TEXT_HASH, text_hash_short=SHORT_TEXT_HASH)
        syntax = CodeCheck(status_ok=True)
        build = CodeCheck(status_ok=False)

        result.add_check(SYNTAX_PHASE, syntax)
        result.add_check(BUILD_PHASE, build)

        assert result.checks == {SYNTAX_PHASE: syntax, BUILD_PHASE: build}

    def test_overwrite_check(self):
        result = BlockCheck(text_hash=FULL_TEXT_HASH, text_hash_short=SHORT_TEXT_HASH)
        original = CodeCheck(status_ok=True)
        replacement = CodeCheck(status_ok=False)
        result.add_check(RUN_PHASE, original)

        result.add_check(RUN_PHASE, replacement)

        assert result.checks == {RUN_PHASE: replacement}
        assert result.checks[RUN_PHASE] is replacement


# ---------------------------------------------------------------------------
# T-checks-04: to_json_file / from_json_file round-trip
# ---------------------------------------------------------------------------

class TestBlockCheckJsonRoundTrip:
    def test_round_trip_top_level_fields(
        self, tmp_path, result_with_phases, serialized_result
    ):
        path = str(tmp_path / RESULT_FILENAME)
        result_with_phases.to_json_file(path)

        restored = BlockCheck.from_json_file(path)

        assert restored is not None
        assert restored.text_hash == serialized_result["text_hash"]
        assert restored.text_hash_short == serialized_result["text_hash_short"]
        assert restored.accumulated_text_hash == serialized_result["accumulated_text_hash"]
        assert restored.accumulated_text_hash_short == serialized_result["accumulated_text_hash_short"]
        assert restored.timestamp == serialized_result["timestamp"]
        assert restored.status_ok is True
        assert restored.fingerprint == serialized_result["fingerprint"]
        assert restored.completed_checks == [BUILD_PHASE, SYNTAX_PHASE]

    def test_to_json_file_writes_the_per_phase_checks(
        self, tmp_path, result_with_phases, serialized_result
    ):
        """A saved BlockCheck must carry its per-phase checks into the JSON.

        Reloading them is covered separately so that losing the written detail
        fails the suite on its own."""
        path = tmp_path / RESULT_FILENAME

        result_with_phases.to_json_file(str(path))

        assert json.loads(path.read_text(encoding="utf-8")) == serialized_result

    def test_loads_independently_authored_json(self, tmp_path, serialized_result):
        path = tmp_path / RESULT_FILENAME
        path.write_text(RECORD_FIXTURE.read_text(encoding="utf-8"), encoding="utf-8")

        restored = BlockCheck.from_json_file(str(path))

        assert restored is not None
        assert restored.text_hash == serialized_result["text_hash"]
        assert restored.text_hash_short == serialized_result["text_hash_short"]
        assert restored.accumulated_text_hash == serialized_result["accumulated_text_hash"]
        assert restored.accumulated_text_hash_short == serialized_result["accumulated_text_hash_short"]
        assert restored.timestamp == serialized_result["timestamp"]
        assert restored.status_ok is True
        assert restored.fingerprint == serialized_result["fingerprint"]
        assert restored.completed_checks == [BUILD_PHASE, SYNTAX_PHASE]
        assert set(restored.checks) == {BUILD_PHASE, SYNTAX_PHASE}

        for phase, expected in serialized_result["checks"].items():
            assert isinstance(restored.checks[phase], CodeCheck)
            assert vars(restored.checks[phase]) == expected

    def test_round_trip_preserves_the_per_phase_checks(
        self, tmp_path, result_with_phases, serialized_result
    ):
        """Saved checks reload as typed records with every field preserved."""
        path = str(tmp_path / RESULT_FILENAME)
        result_with_phases.to_json_file(path)

        restored = BlockCheck.from_json_file(path)

        assert restored is not None
        assert set(restored.checks) == {BUILD_PHASE, SYNTAX_PHASE}

        for phase, expected in serialized_result["checks"].items():
            reloaded = restored.checks[phase]
            assert isinstance(reloaded, CodeCheck)
            assert reloaded is not result_with_phases.checks[phase]
            assert vars(reloaded) == expected

    def test_explicit_filename(self, tmp_path):
        result = BlockCheck(text_hash=FULL_TEXT_HASH, text_hash_short=SHORT_TEXT_HASH)
        path = str(tmp_path / RESULT_FILENAME)
        result.to_json_file(path)

        restored = BlockCheck.from_json_file(path)

        assert restored is not None
        assert restored.text_hash == FULL_TEXT_HASH

    def test_default_filename(self, tmp_path, monkeypatch):
        """to_json_file() and from_json_file() with default filename work when
        cwd is set to tmp_path."""
        monkeypatch.chdir(tmp_path)
        result = BlockCheck(text_hash=FULL_TEXT_HASH, text_hash_short=SHORT_TEXT_HASH)

        result.to_json_file()
        restored = BlockCheck.from_json_file()

        assert (tmp_path / DEFAULT_RESULT_FILENAME).is_file()
        assert restored is not None
        assert restored.text_hash == FULL_TEXT_HASH


# ---------------------------------------------------------------------------
# T-checks-05: from_json_file() with nonexistent file
# ---------------------------------------------------------------------------

class TestBlockCheckFromJsonMissing:
    def test_nonexistent_file_returns_none(self, tmp_path):
        path = tmp_path / RESULT_FILENAME

        assert BlockCheck.from_json_file(str(path)) is None

    def test_nonexistent_default_returns_none(self, tmp_path, monkeypatch):
        monkeypatch.chdir(tmp_path)

        assert BlockCheck.from_json_file() is None


# ---------------------------------------------------------------------------
# T-checks-06: Adversarial
# ---------------------------------------------------------------------------

class TestBlockCheckAdversarial:
    def test_overwrite_existing_file(self, tmp_path):
        path = str(tmp_path / RESULT_FILENAME)
        original_hash = "earlier-result"
        original = BlockCheck(text_hash=original_hash, text_hash_short=SHORT_TEXT_HASH)
        original.to_json_file(path)
        replacement = BlockCheck(
            text_hash=FULL_TEXT_HASH, text_hash_short=SHORT_TEXT_HASH
        )

        replacement.to_json_file(path)
        restored = BlockCheck.from_json_file(path)

        assert restored is not None
        assert restored.text_hash == FULL_TEXT_HASH
        assert restored.text_hash != original_hash

    def test_empty_json_raises_type_error(self, tmp_path):
        """from_json_file() with '{}' should raise TypeError because __init__
        requires text_hash and text_hash_short."""
        path = tmp_path / RESULT_FILENAME
        path.write_text("{}", encoding="utf-8")

        with pytest.raises(TypeError):
            BlockCheck.from_json_file(str(path))

    def test_from_json_file_none_argument_uses_default(self, tmp_path, monkeypatch):
        """Passing None explicitly is equivalent to omitting the argument."""
        monkeypatch.chdir(tmp_path)

        assert BlockCheck.from_json_file(None) is None


# ---------------------------------------------------------------------------
# Restoring saved check records
# ---------------------------------------------------------------------------

class TestBlockCheckRestoredMetadata:
    def test_fingerprint_round_trip(
        self, tmp_path, result_with_phases, serialized_result
    ):
        path = str(tmp_path / RESULT_FILENAME)
        result_with_phases.to_json_file(path)

        restored = BlockCheck.from_json_file(path)

        assert restored is not None
        assert restored.fingerprint == serialized_result["fingerprint"]

    def test_constructor_preserves_typed_and_serialized_checks(self, serialized_result):
        typed = CodeCheck(**serialized_result["checks"][SYNTAX_PHASE])
        serialized = serialized_result["checks"][BUILD_PHASE]

        result = BlockCheck(
            text_hash=FULL_TEXT_HASH,
            text_hash_short=SHORT_TEXT_HASH,
            checks={SYNTAX_PHASE: typed, BUILD_PHASE: serialized},
        )

        assert set(result.checks) == {SYNTAX_PHASE, BUILD_PHASE}
        assert result.checks[SYNTAX_PHASE] is typed
        assert isinstance(result.checks[BUILD_PHASE], CodeCheck)
        assert vars(result.checks[BUILD_PHASE]) == serialized

    @pytest.mark.parametrize(
        "checks",
        [
            pytest.param([True], id="phase-collection-is-not-a-mapping"),
            pytest.param({SYNTAX_PHASE: None}, id="phase-is-not-a-record"),
            pytest.param({SYNTAX_PHASE: {"unknown": True}}, id="unknown-phase-field"),
        ],
    )
    def test_invalid_nested_check_is_not_silently_dropped(self, checks):
        with pytest.raises((TypeError, AttributeError)):
            BlockCheck(
                text_hash=FULL_TEXT_HASH, text_hash_short=SHORT_TEXT_HASH, checks=checks
            )

    def test_raw_build_outcome_round_trip(self, tmp_path, result_with_phases):
        """An expected compiler failure can still meet the phase expectation."""
        path = str(tmp_path / RESULT_FILENAME)
        result_with_phases.to_json_file(path)

        restored = BlockCheck.from_json_file(path)

        assert restored is not None
        assert restored.checks[BUILD_PHASE].returncode == 23
        assert restored.checks[BUILD_PHASE].status_ok is True

    def test_legacy_phase_without_raw_outcome_still_loads(self, tmp_path):
        path = tmp_path / RESULT_FILENAME
        legacy_version = "legacy-compiler"
        path.write_text(
            json.dumps(
                {
                    "text_hash": FULL_TEXT_HASH,
                    "text_hash_short": SHORT_TEXT_HASH,
                    "status_ok": True,
                    "checks": {
                        BUILD_PHASE: {"status_ok": True, "version": legacy_version}
                    },
                }
            ),
            encoding="utf-8",
        )

        restored = BlockCheck.from_json_file(str(path))

        assert restored is not None
        assert isinstance(restored.checks[BUILD_PHASE], CodeCheck)
        assert restored.checks[BUILD_PHASE].returncode is None
        assert restored.checks[BUILD_PHASE].version == legacy_version
        assert restored.fingerprint is None
        assert restored.completed_checks is None
        assert restored.accumulated_text_hash is None
        assert restored.accumulated_text_hash_short is None
