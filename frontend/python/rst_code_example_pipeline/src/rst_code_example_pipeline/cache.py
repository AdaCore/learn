"""Decide whether a saved code-block check can be used again.

The [check_code_block.check_block() function](check_code_block.py) calls
[input_fingerprint()](cache.py) to identify its current inputs and
[can_reuse()](cache.py) to validate a loaded result. Neither function runs
the example's checks. For a source-checkout overview, see
[saved-result reuse](../../ARCHITECTURE.md#reusing-a-saved-result).
"""

from __future__ import annotations

import hashlib
import json
from pathlib import Path
from collections.abc import Mapping

from . import blocks
from . import constants
from . import toolchain_setup


def input_fingerprint(block: blocks.CodeBlock, max_columns: int,
                      versions: dict[str, str],
                      env: Mapping[str, str] | None = None) -> str | None:
    """Return a full SHA-512 digest of the inputs available for this block's check.

    The caller must first change into the directory containing the block's
    extracted files. The digest covers block declarations, source and project
    contents, relevant executable paths and versions, ``max_columns``, and the
    checking and toolchain modules, the occurrence-lock implementation, and
    bundled configuration. It also includes source and project files
    accumulated from earlier blocks in the same project. The original document
    path, source line numbers, active state, and
    [CodeBlock.extraction](blocks.py) information do not affect it. Recorded
    source digests in [CodeBlock.effective_sources](blocks.py) do affect it.
    This function does not confirm that extraction is up to date.
    Source bytes, module bytes, and the final serialized input mapping use
    [SHA-512](https://docs.python.org/3/library/hashlib.html#hashlib.sha512).

    Args:
        block (blocks.CodeBlock): The [block description](blocks.py), including
            declarations and extracted filenames.
        max_columns (int): Ada syntax-check line limit; zero means no limit.
        versions (dict[str, str]): Version banner lines obtained by the caller,
            keyed by executable name. Only tools needed for this block's
            language and requested checks must have known versions. Supply
            ``gcc`` for Ada or C, and ``gnat`` for Ada; add ``gprbuild`` for
            an Ada build or proof, and ``gnatprove`` for Ada proof.
        env (Mapping[str, str], optional): Environment used for version probes and
            checking. Executable lookup uses its PATH when supplied, or the current
            process search path when None. Keep temporary command links usable for
            the entire call.

    Returns:
        str, optional: The input digest, or None if a required executable or
        version is unavailable, an input cannot be read, or serialization
        fails. None means a saved result cannot be reused; the caller may
        still attempt fresh checks.

    Note:
        The source-checkout [input explanation](../../ARCHITECTURE.md#identifying-the-inputs-to-a-check)
        describes the included files and tools in detail.
    """
    tools = {"gcc"} if block.language in ("ada", "c") else set()
    if block.language == "ada":
        tools.add("gnat")
        if block.compile_it or block.prove_it:
            tools.add("gprbuild")
        if block.prove_it:
            tools.add("gnatprove")

    identities = {}
    for tool in sorted(tools):
        version = versions.get(tool)
        executable = toolchain_setup.executable(tool, env)
        if not version or version == "<unknown>" or executable is None:
            return None
        identities[tool] = (str(Path(executable).resolve()), version)

    declarations = {
        key: value for key, value in vars(block).items()
        if key not in {"rst_file", "line_start", "line_end", "active",
                       "extraction"}
    }
    try:
        # Include accumulated sources as well as this block's own files.
        names = set(block.source_files)
        names.update(p.name for p in Path.cwd().iterdir()
                     if p.suffix in {".adb", ".ads", ".c", ".h", ".gpr", ".adc"}
                     and p.is_file())
        names.update(name for name in (block.project_filename,
                                      block.spark_project_filename)
                     if name is not None)
        sources = {name: hashlib.sha512(Path(name).read_bytes()).hexdigest()
                   for name in sorted(names)}
        package = Path(__file__).parent
        revision = {
            name: hashlib.sha512((package / name).read_bytes()).hexdigest()
            for name in ("cache.py", "check_code_block.py", "checks.py", "constants.py",
                         "toolchain_setup.py", "toolchain_info.py", "execution.py", "data/toolchain.ini")
        }
        fingerprint = {
            "schema": 1,
            "declarations": declarations,
            "sources": sources,
            "tools": identities,
            "max_columns": max_columns,
            "checker": revision,
        }
        data = json.dumps(fingerprint, sort_keys=True, ensure_ascii=True)
    except (OSError, TypeError, ValueError):
        return None
    return hashlib.sha512(data.encode("utf-8")).hexdigest()


def can_reuse(record, fingerprint: str | None,
              block: blocks.CodeBlock) -> bool:
    """Return whether a loaded result supplies this block's checking outcome.

    The caller must use the block's extracted directory as the working
    directory, so relative diagnostic paths resolve there. This function
    compares the current and saved fingerprints, validates the saved phase
    records, and checks that referenced diagnostic logs are regular files.
    It does not run checks, read source contents, or inspect log contents.

    Args:
        record (checks.BlockCheck): A [saved result](checks.py) whose phase
            dictionaries have already been restored as [CodeCheck](checks.py) objects.
        fingerprint (str, optional): The current digest returned by
            [input_fingerprint()](cache.py). None always prevents reuse.
        block (blocks.CodeBlock): The [block description](blocks.py) whose
            declarations determine which phases must be present.

    Returns:
        bool: True if the inputs match and the result has the required phase
        records, a matching list of completed phase names, and Boolean
        statuses. An overall success cannot contain a failed phase. A saved
        failure can also be reused.

        For a block that is not syntax-only, a recorded build must have an
        integer command exit code consistent with its status and the declared
        compile-error expectation. A runnable
        Ada or C block needs a run record unless syntax or build checking
        failed, or an expected compilation error actually occurred. Build
        and run records must name logs, as must Ada proof records. Every
        referenced log must exist as a regular file. If any of these checks
        fails, this function returns False.

    Note:
        The source-checkout [reuse explanation](../../ARCHITECTURE.md#reusing-a-saved-result)
        describes how the checking function uses this decision.
    """
    if fingerprint is None or record.fingerprint != fingerprint:
        return False
    if not isinstance(record.status_ok, bool):
        return False
    if record.completed_checks != sorted(record.checks):
        return False
    if record.status_ok and any(check.status_ok is False
                                for check in record.checks.values()):
        return False
    required = set()
    if constants.CLASS_NOSYNTAX_CHECK not in block.classes:
        required.add("SYNTAX")
    if not block.syntax_only:
        required.add("BUTTONS")
        if block.compile_it and block.language in ("ada", "c"):
            required.add("BUILD")
        if block.prove_it:
            required.add("PROVE")
        expected_compile_error = {
            "ada": constants.CLASS_ADA_EXPECT_COMPILE_ERROR,
            "c": constants.CLASS_C_EXPECT_COMPILE_ERROR,
        }.get(block.language) in block.classes
        syntax = record.checks.get("SYNTAX")
        build = record.checks.get("BUILD")
        if build is not None and (
                type(build.returncode) is not int or
                build.status_ok != (build.returncode == 0 or
                                    expected_compile_error)):
            return False
        expected_compile_failed = (expected_compile_error and
                                   build is not None and
                                   build.returncode != 0)
        if (block.language in ("ada", "c") and block.run_it and
                not expected_compile_failed and
                (syntax is None or syntax.status_ok is not False) and
                (build is None or build.status_ok is not False)):
            required.add("RUN")
    try:
        logged = {"BUILD", "RUN"}
        if block.language == "ada":
            logged.add("PROVE")
        return required.issubset(record.checks) and all(
            isinstance(check.status_ok, bool) and
            (name not in logged or check.logfile is not None) and
            (check.logfile is None or
             isinstance(check.logfile, str) and Path(check.logfile).is_file())
            for name, check in record.checks.items())
    except (OSError, ValueError):
        return False
