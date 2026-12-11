"""Effective-input identities and completed-result validation."""

import copy
import os
from pathlib import Path
from typing import Any

import pytest

from rst_code_example_pipeline import cache, constants, toolchain_setup
from rst_code_example_pipeline.blocks import CodeBlock
from rst_code_example_pipeline.checks import BlockCheck, CodeCheck

RUN_LOG_NAME = "run.log"
MAIN_SOURCE_NAME = "main.adb"
PROJECT_FILE_NAME = "program.gpr"
PROOF_PROJECT_FILE_NAME = "spark.gpr"
GENERATED_SOURCE_NAME = "generated.custom"

# These are fixture names and contract phases, independent of the cache's
# implementation and its declaration/revision dictionaries.
EFFECTIVE_INPUT_FILES = (
    MAIN_SOURCE_NAME,
    "dependency.ads",
    "support.c",
    "helper.h",
    PROJECT_FILE_NAME,
    PROOF_PROJECT_FILE_NAME,
    "config.adc",
)
TOOL_NAMES = ("gcc", "gnat", "gprbuild", "gnatprove")
COMPLETED_PHASES = ("SYNTAX", "BUILD", "RUN", "PROVE", "BUTTONS")
SAVED_FINGERPRINT = "saved input identity"
DEFAULT_COLUMN_LIMIT = 80


@pytest.fixture(autouse=True)
def isolate_cache_files(work_dir):
    """Keep complete phase evidence and any damaged variants in scratch."""
    return work_dir


def _block(**changes):
    fields: dict[str, Any] = dict(
        rst_file="course.rst",
        line_start=3,
        line_end=9,
        text="procedure Main is begin null; end Main;",
        language="ada",
        project="Example",
        main_file=MAIN_SOURCE_NAME,
        gnat_version=["default", "compiler"],
        gnatprove_version=["default", "prover"],
        gprbuild_version=["default", "builder"],
        compiler_switches=["-gnata"],
        classes=[],
        manual_chop=False,
        buttons=["run", "prove"],
        source_files=[MAIN_SOURCE_NAME],
        project_filename=PROJECT_FILE_NAME,
        spark_project_filename=PROOF_PROJECT_FILE_NAME,
        project_main_file=MAIN_SOURCE_NAME,
    )
    fields.update(changes)
    return CodeBlock(**fields)


@pytest.fixture
def inputs(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    for name in EFFECTIVE_INPUT_FILES:
        (tmp_path / name).write_text("original " + name)

    binaries = tmp_path / "bin"
    binaries.mkdir()

    for name in TOOL_NAMES:
        (binaries / name).write_text("executable identity")
        (binaries / name).chmod(0o755)
    (binaries / "gnatprove").write_bytes(b"\x7fELFfixture")
    config = tmp_path / "share/spark/config/gnatprove.conf"
    config.parent.mkdir(parents=True)
    config.write_text("test configuration")
    backends = tmp_path / "libexec/spark/bin"
    backends.mkdir(parents=True)
    for name in ("gnat2why", "gnatwhy3", "why3", "spark_report", "z3"):
        (backends / name).write_text("installed backend")
        (backends / name).chmod(0o755)

    monkeypatch.setattr(
        toolchain_setup,
        "executable",
        lambda name, env=None: str(binaries / name),
    )
    versions = {name: f"{name} fixture version" for name in TOOL_NAMES}

    return _block(), versions


# ---------------------------------------------------------------------------
# Identifying effective source inputs
# ---------------------------------------------------------------------------

def test_unchanged_inputs_have_repeatable_strong_identity(inputs):
    block, versions = inputs
    first = cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions)

    assert first is not None and len(first) == 128
    assert (
        cache.input_fingerprint(
            copy.deepcopy(block), DEFAULT_COLUMN_LIMIT, dict(versions)
        )
        == first
    )


@pytest.mark.parametrize("name", EFFECTIVE_INPUT_FILES)
def test_each_effective_source_or_project_byte_matters(inputs, name):
    block, versions = inputs
    before = cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions)
    Path(name).write_text("changed bytes")

    assert before is not None
    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions) != before


def test_declared_nonstandard_source_extension_is_read(inputs):
    block, versions = inputs
    Path(GENERATED_SOURCE_NAME).write_text("first")
    block.source_files.append(GENERATED_SOURCE_NAME)
    before = cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions)
    Path(GENERATED_SOURCE_NAME).write_text("second")

    assert before is not None
    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions) != before


def test_generated_logs_binaries_and_subdirectories_do_not_change_identity(inputs):
    block, versions = inputs
    before = cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions)
    Path(RUN_LOG_NAME).write_text("a different run")
    Path("main").write_bytes(b"executable")
    Path("directory.adb").mkdir()

    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions) == before


@pytest.mark.parametrize(
    "field,value",
    [
        ("text", "different code"),
        ("language", "c"),
        ("project", "Other"),
        ("main_file", "other.adb"),
        ("compiler_switches", ["-gnat2022"]),
        ("classes", ["ada-expect-compile-error"]),
        ("buttons", ["compile"]),
        ("manual_chop", True),
        ("syntax_only", True),
        ("no_check", True),
        ("compile_it", False),
        ("run_it", False),
        ("prove_it", False),
        ("source_files", [MAIN_SOURCE_NAME, "dependency.ads"]),
        ("project_main_file", "other.adb"),
        ("gnat_version", ["selected", "other"]),
        ("gnatprove_version", ["selected", "other"]),
        ("gprbuild_version", ["selected", "other"]),
    ],
)
def test_each_checking_declaration_changes_identity(inputs, field, value):
    block, versions = inputs
    before = cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions)
    setattr(block, field, value)

    assert before is not None
    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions) != before


@pytest.mark.parametrize(
    "field,value",
    [
        ("rst_file", "moved.rst"),
        ("line_start", 100),
        ("line_end", 120),
        ("active", False),
        ("extraction", {"key": "new extraction provenance"}),
    ],
)
def test_source_location_does_not_invalidate_same_effective_check(inputs, field, value):
    block, versions = inputs
    before = cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions)
    setattr(block, field, value)

    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions) == before


def test_checking_column_limit_changes_identity(inputs):
    block, versions = inputs

    assert cache.input_fingerprint(
        block, DEFAULT_COLUMN_LIMIT, versions
    ) != cache.input_fingerprint(block, 50, versions)


# ---------------------------------------------------------------------------
# Tool versions and executable paths
# ---------------------------------------------------------------------------

def test_proof_backend_changes_while_driver_version_stays_fixed(inputs):
    block, versions = inputs
    before = cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions)
    assert before is not None
    backend = Path.cwd() / "libexec/spark/bin/gnat2why"
    backend.write_text("changed translator")
    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions) != before
    backend.write_text("installed backend")
    restored = cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions)
    assert restored is not None
    helper = backend.with_name("another-report-helper")
    helper.write_text("report generator")
    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions) != restored
    helper.unlink()
    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions) == restored
    backend.unlink()
    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions) is None


@pytest.mark.parametrize("damage", ["missing-config", "directory-cycle", "named-pipe", "empty-boot-id"])
def test_unidentifiable_proof_installation_disables_only_proof_reuse(inputs, monkeypatch, damage):
    block, versions = inputs
    syntax_block = _block(buttons=[])
    syntax_before = cache.input_fingerprint(syntax_block, DEFAULT_COLUMN_LIMIT, versions)
    assert syntax_before is not None
    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions) is not None

    spark = Path.cwd() / "share/spark"
    if damage == "missing-config":
        (spark / "config/gnatprove.conf").unlink()
    elif damage == "directory-cycle":
        (spark / "loop").symlink_to(spark, target_is_directory=True)
    elif damage == "named-pipe":
        os.mkfifo(spark / "pipe")
    else:
        read_text = Path.read_text

        def empty_boot_id(path, *args, **kwargs):
            if path == Path("/proc/sys/kernel/random/boot_id"):
                return "\n"
            return read_text(path, *args, **kwargs)

        monkeypatch.setattr(Path, "read_text", empty_boot_id)

    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions) is None
    assert cache.input_fingerprint(syntax_block, DEFAULT_COLUMN_LIMIT, versions) == syntax_before


@pytest.mark.parametrize("tool", TOOL_NAMES)
def test_each_relevant_tool_version_changes_identity(inputs, tool):
    block, versions = inputs
    before = cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions)
    versions[tool] += " upgraded"

    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions) != before


@pytest.mark.parametrize("tool", TOOL_NAMES)
def test_relevant_executable_path_changes_identity(inputs, monkeypatch, tool):
    block, versions = inputs
    before = cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions)
    original = toolchain_setup.executable
    monkeypatch.setattr(
        toolchain_setup,
        "executable",
        lambda name, env=None: "/different/" + name if name == tool else original(name),
    )

    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions) != before


@pytest.mark.parametrize("version", [None, "", "<unknown>"])
def test_unknown_relevant_version_disables_reuse(inputs, version):
    block, versions = inputs
    if version is None:
        del versions["gcc"]
    else:
        versions["gcc"] = version

    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions) is None


def test_missing_relevant_executable_disables_reuse(inputs, monkeypatch):
    block, versions = inputs
    monkeypatch.setattr(toolchain_setup, "executable", lambda name, env=None: None)

    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions) is None


@pytest.mark.parametrize(
    "language,expected",
    [
        ("ada", {"gcc", "gnat"}),
        ("c", {"gcc"}),
        ("other", set()),
    ],
)
def test_unused_optional_tools_do_not_disable_syntax_cache(
    inputs, monkeypatch, language, expected
):
    block, versions = inputs
    block.language = language
    block.compile_it = block.run_it = block.prove_it = False
    original = toolchain_setup.executable
    calls = []

    def selected(name, env=None):
        calls.append(name)
        return original(name) if name in expected else None

    monkeypatch.setattr(toolchain_setup, "executable", selected)

    # This assertion isolates tool selection from source preprocessing.
    if language == "c":
        block.source_files = []
    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions) is not None
    assert set(calls) == expected


# ---------------------------------------------------------------------------
# Unavailable and invalid inputs
# ---------------------------------------------------------------------------

@pytest.mark.parametrize(
    "name", [MAIN_SOURCE_NAME, PROJECT_FILE_NAME, PROOF_PROJECT_FILE_NAME]
)
def test_missing_declared_input_disables_reuse(inputs, name):
    block, versions = inputs
    Path(name).unlink()

    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions) is None


def test_unserializable_declaration_disables_reuse(inputs):
    block, versions = inputs
    setattr(block, "main_file", object())

    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions) is None


# ---------------------------------------------------------------------------
# Checker implementation identity
# ---------------------------------------------------------------------------

@pytest.mark.parametrize(
    "dependency",
    [
        "cache.py",
        "compiler_inputs.py",
        "check_code_block.py",
        "chapter_checks.py",
        "checks.py",
        "constants.py",
        "toolchain_setup.py",
        "toolchain_info.py",
        "execution.py",
        "data/toolchain.ini",
    ],
)
def test_checker_revision_changes_identity(inputs, monkeypatch, dependency):
    """Each checking dependency invalidates results when its own bytes change.

    The dependency list is an explicit contract, not read from the production
    fingerprint. In particular, changing the checker and its saved-record
    model must be detected independently.
    """
    block, versions = inputs
    before = cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions)

    assert before is not None

    target = Path(cache.__file__).parent / dependency
    original = Path.read_bytes

    def changed_checker(path):
        data = original(path)
        return data + b"\nchanged fixture revision\n" if path == target else data

    monkeypatch.setattr(Path, "read_bytes", changed_checker)

    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions) != before


# ---------------------------------------------------------------------------
# Complete results eligible for reuse
# ---------------------------------------------------------------------------

def _completed_record(block, **changes):
    """A complete successful result, with an explicit phase/log contract.

    Tests below damage one part of this fixture. This does not ask production
    code which phases or logs are required to decide what to write.
    """
    logs = {"BUILD": "build.log", "RUN": RUN_LOG_NAME}
    if block.language == "ada":
        logs["PROVE"] = "prove.log"

    for logfile in logs.values():
        Path(logfile).write_text("the example ran")

    record = BlockCheck(
        text_hash=block.text_hash,
        text_hash_short=block.text_hash_short,
        fingerprint=SAVED_FINGERPRINT,
        status_ok=True,
        checks={
            "SYNTAX": CodeCheck(status_ok=True),
            "BUILD": CodeCheck(status_ok=True, logfile=logs["BUILD"], returncode=0),
            "RUN": CodeCheck(status_ok=True, logfile=logs["RUN"]),
            "PROVE": CodeCheck(status_ok=True, logfile=logs.get("PROVE")),
            "BUTTONS": CodeCheck(status_ok=True),
        },
        completed_checks=["BUILD", "BUTTONS", "PROVE", "RUN", "SYNTAX"],
    )

    for field, value in changes.items():
        setattr(record, field, value)

    return record


@pytest.mark.parametrize("status", [True, False])
def test_completed_boolean_success_and_failure_can_be_reused(status):
    block = _block()

    assert cache.can_reuse(
        _completed_record(block, status_ok=status), SAVED_FINGERPRINT, block
    )


@pytest.mark.parametrize("fingerprint", [None, "changed inputs"])
def test_missing_or_changed_identity_cannot_be_reused(fingerprint):
    block = _block()

    assert not cache.can_reuse(_completed_record(block), fingerprint, block)


@pytest.mark.parametrize("status", [None, 0, 1, "true"])
def test_incomplete_or_malformed_overall_status_cannot_be_reused(status):
    block = _block()

    assert not cache.can_reuse(
        _completed_record(block, status_ok=status), SAVED_FINGERPRINT, block
    )


@pytest.mark.parametrize("phase", COMPLETED_PHASES)
def test_deleted_completed_phase_cannot_be_reused(phase):
    block = _block()
    record = _completed_record(block)
    del record.checks[phase]

    assert not cache.can_reuse(record, SAVED_FINGERPRINT, block)


@pytest.mark.parametrize("phase", ["SYNTAX", "BUILD", "PROVE", "BUTTONS"])
def test_required_phase_must_be_present_even_when_inventory_agrees(phase):
    block = _block()
    record = _completed_record(block)
    del record.checks[phase]
    record.completed_checks = sorted(record.checks)

    assert not cache.can_reuse(record, SAVED_FINGERPRINT, block)


@pytest.mark.parametrize("phase", COMPLETED_PHASES)
def test_required_phase_with_incomplete_status_cannot_be_reused(phase):
    block = _block()
    record = _completed_record(block)
    record.checks[phase].status_ok = None

    assert not cache.can_reuse(record, SAVED_FINGERPRINT, block)


def test_legacy_record_without_completed_inventory_is_not_reused():
    block = _block()
    record = _completed_record(block)
    record.completed_checks = None

    assert not cache.can_reuse(record, SAVED_FINGERPRINT, block)


def test_syntax_only_and_suppressed_syntax_do_not_require_unrequested_phases():
    block = _block(syntax_only=True, classes=[constants.CLASS_NOSYNTAX_CHECK])
    record = _completed_record(block)
    record.checks.clear()
    record.completed_checks = []

    assert cache.can_reuse(record, SAVED_FINGERPRINT, block)


# ---------------------------------------------------------------------------
# Log files required for reuse
# ---------------------------------------------------------------------------

def test_existing_referenced_log_allows_reuse(work_dir):
    block = _block()
    record = _completed_record(block)
    (work_dir / RUN_LOG_NAME).write_text("the example ran")
    record.checks["RUN"].logfile = RUN_LOG_NAME

    assert cache.can_reuse(record, SAVED_FINGERPRINT, block)


@pytest.mark.parametrize("damage", ["missing", "directory", "malformed"])
def test_unusable_referenced_log_prevents_reuse(work_dir, damage):
    block = _block()
    record = _completed_record(block)
    record.checks["RUN"].logfile = RUN_LOG_NAME
    if damage in ("missing", "directory"):
        (work_dir / RUN_LOG_NAME).unlink()
    if damage == "directory":
        (work_dir / RUN_LOG_NAME).mkdir()
    elif damage == "malformed":
        setattr(record.checks["RUN"], "logfile", 42)

    assert not cache.can_reuse(record, SAVED_FINGERPRINT, block)


@pytest.mark.parametrize("error", [OSError("stat failed"), ValueError("bad path")])
def test_log_stat_failure_disables_reuse_without_raising(work_dir, monkeypatch, error):
    block = _block()
    record = _completed_record(block)
    record.checks["RUN"].logfile = RUN_LOG_NAME

    def inaccessible(_path):
        raise error

    monkeypatch.setattr(Path, "is_file", inaccessible)

    assert not cache.can_reuse(record, SAVED_FINGERPRINT, block)


# ---------------------------------------------------------------------------
# Build and run expectations
# ---------------------------------------------------------------------------

@pytest.mark.parametrize("language", ["ada", "c"])
@pytest.mark.parametrize("suppress_syntax", [False, True])
def test_successful_runnable_record_requires_run_even_with_matching_inventory(
    language, suppress_syntax
):
    block = _block(
        language=language,
        classes=([constants.CLASS_NOSYNTAX_CHECK] if suppress_syntax else []),
    )
    record = _completed_record(block)
    del record.checks["RUN"]
    if suppress_syntax:
        del record.checks["SYNTAX"]
    record.completed_checks = sorted(record.checks)

    assert not cache.can_reuse(record, SAVED_FINGERPRINT, block)


@pytest.mark.parametrize("language", ["ada", "c"])
@pytest.mark.parametrize("failed_phase", ["SYNTAX", "BUILD"])
def test_prior_failure_allows_missing_run_for_a_runnable_block(language, failed_phase):
    block = _block(language=language)
    record = _completed_record(block, status_ok=False)
    record.checks[failed_phase].status_ok = False
    if failed_phase == "BUILD":
        record.checks[failed_phase].returncode = 1
    del record.checks["RUN"]
    record.completed_checks = sorted(record.checks)

    assert cache.can_reuse(record, SAVED_FINGERPRINT, block)


@pytest.mark.parametrize(
    "language,expected_class",
    [
        ("ada", constants.CLASS_ADA_EXPECT_COMPILE_ERROR),
        ("c", constants.CLASS_C_EXPECT_COMPILE_ERROR),
    ],
)
def test_expected_compile_failure_allows_missing_requested_run(
    language, expected_class
):
    block = _block(language=language, classes=[expected_class])
    record = _completed_record(block)
    record.checks["BUILD"].returncode = 1
    del record.checks["RUN"]
    record.completed_checks = sorted(record.checks)

    assert cache.can_reuse(record, SAVED_FINGERPRINT, block)


@pytest.mark.parametrize(
    "language,wrong_class",
    [
        ("ada", constants.CLASS_C_EXPECT_COMPILE_ERROR),
        ("c", constants.CLASS_ADA_EXPECT_COMPILE_ERROR),
    ],
)
def test_other_languages_expected_error_does_not_excuse_missing_run(
    language, wrong_class
):
    block = _block(language=language, classes=[wrong_class])
    record = _completed_record(block)
    del record.checks["RUN"]
    record.completed_checks = sorted(record.checks)

    assert not cache.can_reuse(record, SAVED_FINGERPRINT, block)


@pytest.mark.parametrize("phase", COMPLETED_PHASES)
def test_overall_success_with_a_failed_phase_cannot_be_reused(phase):
    block = _block()
    record = _completed_record(block)
    record.checks[phase].status_ok = False
    if phase == "BUILD":
        record.checks[phase].returncode = 1

    assert not cache.can_reuse(record, SAVED_FINGERPRINT, block)


def test_declaration_failure_can_have_successful_individual_phases():
    block = _block()

    assert cache.can_reuse(
        _completed_record(block, status_ok=False), SAVED_FINGERPRINT, block
    )


def test_unrequested_run_does_not_require_a_run_phase():
    block = _block(run_it=False)
    record = _completed_record(block)
    del record.checks["RUN"]
    record.completed_checks = sorted(record.checks)

    assert cache.can_reuse(record, SAVED_FINGERPRINT, block)


# ---------------------------------------------------------------------------
# Log references for individual checking phases
# ---------------------------------------------------------------------------

@pytest.mark.parametrize("status", [True, False])
@pytest.mark.parametrize("phase", ["BUILD", "RUN", "PROVE"])
def test_recorded_tool_phase_requires_log_reference_even_with_complete_status(
    status, phase
):
    block = _block()
    record = _completed_record(block, status_ok=status)
    record.checks[phase].status_ok = status
    if phase == "BUILD" and not status:
        record.checks[phase].returncode = 1
    logfile = record.checks[phase].logfile

    assert logfile is not None
    record.checks[phase].logfile = None
    Path(logfile).unlink()

    assert not cache.can_reuse(record, SAVED_FINGERPRINT, block)


def test_syntax_and_button_phases_legitimately_have_no_log_reference():
    block = _block()
    record = _completed_record(block)

    assert record.checks["SYNTAX"].logfile is None
    assert record.checks["BUTTONS"].logfile is None
    assert cache.can_reuse(record, SAVED_FINGERPRINT, block)


def test_unsupported_c_proof_can_record_failure_without_a_log():
    block = _block(language="c")
    record = _completed_record(block, status_ok=False)
    record.checks["PROVE"].status_ok = False

    assert record.checks["PROVE"].logfile is None
    assert cache.can_reuse(record, SAVED_FINGERPRINT, block)


# ---------------------------------------------------------------------------
# Raw build outcomes and expected failures
# ---------------------------------------------------------------------------

@pytest.mark.parametrize("returncode", [None, True, False, "0", 0.0, [], {}])
def test_unknown_or_noninteger_raw_build_outcome_prevents_reuse(returncode):
    block = _block()
    record = _completed_record(block)
    setattr(record.checks["BUILD"], "returncode", returncode)

    assert not cache.can_reuse(record, SAVED_FINGERPRINT, block)


@pytest.mark.parametrize("language", ["ada", "c"])
@pytest.mark.parametrize(
    "returncode,status,expected_class",
    [
        (0, False, False),
        (0, False, True),
        (1, True, False),
        (1, False, True),
    ],
)
def test_build_status_must_agree_with_raw_outcome_and_expectation(
    language, returncode, status, expected_class
):
    matching_class = (
        constants.CLASS_ADA_EXPECT_COMPILE_ERROR
        if language == "ada"
        else constants.CLASS_C_EXPECT_COMPILE_ERROR
    )
    block = _block(
        language=language, classes=[matching_class] if expected_class else []
    )
    record = _completed_record(block, status_ok=False)
    record.checks["BUILD"].returncode = returncode
    record.checks["BUILD"].status_ok = status

    assert not cache.can_reuse(record, SAVED_FINGERPRINT, block)


@pytest.mark.parametrize("language", ["ada", "c"])
def test_expected_compile_error_class_with_successful_build_still_requires_run(
    language,
):
    matching_class = (
        constants.CLASS_ADA_EXPECT_COMPILE_ERROR
        if language == "ada"
        else constants.CLASS_C_EXPECT_COMPILE_ERROR
    )
    block = _block(language=language, classes=[matching_class])
    record = _completed_record(block, status_ok=False)
    record.checks["BUTTONS"].status_ok = False
    del record.checks["RUN"]
    record.completed_checks = sorted(record.checks)

    assert record.checks["BUILD"].returncode == 0
    assert not cache.can_reuse(record, SAVED_FINGERPRINT, block)


@pytest.mark.parametrize("returncode", [1, 2, -9])
def test_actual_nonzero_expected_compiler_outcome_can_suppress_run(returncode):
    block = _block(classes=[constants.CLASS_ADA_EXPECT_COMPILE_ERROR])
    record = _completed_record(block)
    record.checks["BUILD"].returncode = returncode
    del record.checks["RUN"]
    record.completed_checks = sorted(record.checks)

    assert cache.can_reuse(record, SAVED_FINGERPRINT, block)


@pytest.mark.toolchain
def test_c_header_search_rechecks_nested_and_shadowed_inputs(tmp_path, monkeypatch):
    from shutil import which

    compiler = which("gcc")
    if compiler is None:
        pytest.skip("requires GCC")
    early, late = tmp_path / "early headers", tmp_path / "late headers"
    early.mkdir()
    late.mkdir()
    (tmp_path / "main.c").write_text("#include <outer.h>\nint value = ANSWER;\n")
    (late / "outer.h").write_text("#include <inner.h>\n")
    (late / "inner.h").write_text("#define ANSWER 1\n")
    monkeypatch.chdir(tmp_path)
    block = _block(language="c", source_files=["main.c"], buttons=["compile"])
    env = dict(os.environ, CPATH=os.pathsep.join(map(str, (early, late))))
    first = cache._external_inputs(block, compiler, env)
    assert first is not None
    assert cache._external_inputs(block, compiler, env) == first
    (early / "inner.h").write_text("#define ANSWER 2\n")
    changed = cache._external_inputs(block, compiler, env)
    assert changed is not None and changed != first
    (early / "inner.h").write_text("#error broken header\n")
    assert cache._external_inputs(block, compiler, env) is None


@pytest.mark.parametrize("kind", ["-gnatec", "-gnatec="])
def test_external_ada_input_contents_at_a_fixed_path(inputs, tmp_path, kind):
    block, versions = inputs
    dependency = tmp_path / "external" / "custom.adc"
    dependency.parent.mkdir()
    env = {}
    block.compiler_switches.append(kind + str(dependency))
    dependency.write_text("before")
    before = cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions, env)
    assert before is not None
    dependency.write_text("after")
    after = cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions, env)
    assert after is not None and after != before
    dependency.unlink()
    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions, env) is None

def test_external_project_can_supply_unknown_compiler_inputs(inputs, tmp_path):
    block, versions = inputs
    config = tmp_path / "custom.cgpr"
    config.write_text("configuration project Custom is end Custom;")
    assert cache.input_fingerprint(block, DEFAULT_COLUMN_LIMIT, versions,
                                   {"GPR_CONFIG": str(config)}) is None


@pytest.mark.toolchain
def test_selected_precompiled_header_requires_a_real_check(tmp_path, monkeypatch):
    import shutil
    import subprocess

    compiler = shutil.which("gcc")
    if compiler is None:
        pytest.skip("requires GCC")
    monkeypatch.chdir(tmp_path)
    (tmp_path / "header.h").write_text("#define ANSWER 1\n")
    (tmp_path / "main.c").write_text('#include "header.h"\nint value = ANSWER;\n')
    block = _block(language="c", source_files=["main.c"], buttons=["no"])
    assert cache._external_inputs(block, compiler, os.environ) is not None
    subprocess.run([compiler, "-x", "c-header", "header.h", "-o", "header.h.gch"], check=True)
    assert cache._external_inputs(block, compiler, os.environ) is None
