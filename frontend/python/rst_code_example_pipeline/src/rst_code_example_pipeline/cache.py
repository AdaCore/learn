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
import os
import stat
import subprocess
from pathlib import Path
from collections.abc import Mapping

from . import blocks
from . import compiler_inputs
from . import constants
from . import toolchain_setup


def _proof_tools(driver: Path) -> str | None:
    """Identify a local bundled proof installation without reading its binaries.

    Device/inode and change times identify in-place replacements on this
    host. The boot ID prevents comparing these local identities across hosts.
    """
    root = driver.parent.parent
    if root in (Path("/"), Path("/usr"), Path("/usr/local")):
        return None
    with driver.open("rb", buffering=0) as stream:
        if stream.read(4) != b"\x7fELF":
            return None
    private_bin = root / "libexec/spark/bin"
    if not (root / "share/spark/config/gnatprove.conf").is_file():
        return None
    for name in ("gnat2why", "gnatwhy3", "why3", "spark_report"):
        binary = private_bin / name
        if not binary.is_file() or not os.access(binary, os.X_OK):
            return None
    entries = {}
    ancestors = set()

    def visit(path: str, name: str, metadata: os.stat_result) -> None:
        if stat.S_ISDIR(metadata.st_mode):
            key = (metadata.st_dev, metadata.st_ino)
            if key in ancestors:
                raise ValueError("Cycle in GNATprove installation")
            ancestors.add(key)
            with os.scandir(path) as children:
                for child in children:
                    visit(child.path, name + "/" + child.name, child.stat())
            ancestors.remove(key)
        elif stat.S_ISREG(metadata.st_mode):
            entries[name] = (metadata.st_mode, metadata.st_dev, metadata.st_ino,
                             metadata.st_size, metadata.st_mtime_ns, metadata.st_ctime_ns)
        else:
            raise ValueError("Unexpected file in GNATprove installation")

    visit(str(driver), "bin/gnatprove", driver.stat())
    for name in ("libexec/spark", "share/spark", "lib", "include"):
        path = root / name
        if path.exists():
            visit(str(path), name, path.stat())
    boot = Path("/proc/sys/kernel/random/boot_id").read_text().strip()
    if not boot:
        return None
    return hashlib.sha256(json.dumps([boot, entries], sort_keys=True).encode()).hexdigest()


def _external_inputs(block: blocks.CodeBlock, compiler: str,
                     env: Mapping[str, str], directory: Path = Path(".")) -> dict[str, str] | None:
    """Resolve compiler inputs in the block directory with the actual tool environment."""
    inputs = {}
    if block.language == "c":
        # GCC can load linker scripts and thin archive members found through
        # LIBRARY_PATH. The spelling of the path cannot identify their inputs.
        if block.compile_it and block.project_main_file and "LIBRARY_PATH" in env:
            return None
        files = set()
        if constants.CLASS_NOSYNTAX_CHECK not in block.classes:
            files.update(block.source_files)
        if block.compile_it:
            files.update(path.name for path in directory.glob("*.c"))
        for name in sorted(files):
            if Path(name).suffix not in (".c", ".h"):
                return None
            # Re-resolve the include graph. Re-reading yesterday's header
            # paths misses a new header earlier on the same search path.
            preprocessing = subprocess.run(
                [compiler, "-E", "-fpch-preprocess", name], env=env, cwd=directory, capture_output=True)
            # A selected precompiled header can embed macros and other files
            # that are absent from ordinary preprocessor output.
            if (preprocessing.returncode != 0 or
                    b"#pragma GCC pch_preprocess" in preprocessing.stdout):
                return None
            inputs[name] = hashlib.sha256(preprocessing.stdout).hexdigest()
            inputs["diagnostics:" + name] = hashlib.sha256(preprocessing.stderr).hexdigest()
    elif block.language == "ada":
        inputs.update(compiler_inputs.configuration_pragmas(block.compiler_switches))
        if (block.compile_it or block.prove_it) and env.get("GPR_CONFIG"):
            # The configuration project can import projects or supply compiler
            # options referring to files outside the extracted example.
            return None
    return inputs


def input_fingerprint(block: blocks.CodeBlock, max_columns: int,
                      versions: dict[str, str],
                      env: Mapping[str, str] | None = None) -> str | None:
    """Return a hash of the inputs available for checking this block.

    The caller must first change into the directory containing the block's
    extracted files. The fingerprint covers block declarations, source and
    project contents, relevant tool paths and versions, ``max_columns``, and the
    checking and toolchain modules, the occurrence-lock implementation, and
    bundled configuration. It also includes source and project files
    accumulated from earlier blocks in the same project. The original document
    path, source line numbers, active state, and
    [CodeBlock.extraction](blocks.py) information do not affect it. Recorded
    source hashes in [CodeBlock.effective_sources](blocks.py) do affect it.
    This function does not confirm that extraction is up to date.
    The function hashes source and module bytes, then hashes the serialized
    mapping of inputs to produce the fingerprint.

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
    try:
        identities = tool_identities(block, versions, env)
        if identities is None:
            return None
        external = _external_inputs(block, identities.get("gcc", ("",))[0],
                                    os.environ if env is None else env)
        if external is None:
            return None
        return fingerprint(block, max_columns, identities, external,
                           source_hashes(block, Path.cwd()), checker_revision())
    except (OSError, RuntimeError, TypeError, ValueError):
        return None


def versioned_tools(block: blocks.CodeBlock) -> set[str]:
    """Return tools whose identity affects this block's checks."""
    tools = {"gcc"} if block.language in ("ada", "c") else set()
    if block.language == "ada":
        tools.add("gnat")
        if block.compile_it or block.prove_it:
            tools.add("gprbuild")
        if block.prove_it:
            tools.add("gnatprove")

    return tools


def tool_identities(block: blocks.CodeBlock, versions: dict[str, str],
                    env: Mapping[str, str] | None, proof_identity=None) -> dict | None:
    """Resolve the tool versions, executables and proof installation used by a check."""
    identities = {}
    for tool in sorted(versioned_tools(block)):
        version = versions.get(tool)
        executable = toolchain_setup.executable(tool, env)
        if not version or version == "<unknown>" or executable is None:
            return None
        identities[tool] = (str(Path(executable).resolve()), version)

    if block.language == "ada" and block.prove_it:
        proof_tools = (proof_identity or _proof_tools)(Path(identities["gnatprove"][0]))
        if proof_tools is None:
            return None
        identities["proof_backends"] = ("installation", proof_tools)
    return identities


def source_hashes(block: blocks.CodeBlock, directory: Path) -> dict[str, str]:
    """Read the extracted sources and project/configuration files from disk."""
    names = set(block.source_files)
    names.update(p.name for p in directory.iterdir()
                 if p.suffix in {".adb", ".ads", ".c", ".h", ".gpr", ".adc"}
                 and p.is_file())
    names.update(name for name in (block.project_filename,
                                  block.spark_project_filename)
                 if name is not None)
    return {name: hashlib.sha512((directory / name).read_bytes()).hexdigest()
            for name in sorted(names)}


def checker_revision() -> dict[str, str]:
    """Hash the checking implementation and its bundled configuration."""
    package = Path(__file__).parent
    return {
        name: hashlib.sha512((package / name).read_bytes()).hexdigest()
        for name in ("cache.py", "compiler_inputs.py", "check_code_block.py", "checks.py", "constants.py",
                     "toolchain_setup.py", "toolchain_info.py", "execution.py", "chapter_checks.py", "data/toolchain.ini")
    }


def fingerprint(block: blocks.CodeBlock, max_columns: int, identities: dict,
                external: dict, sources: dict, revision: dict) -> str:
    """Combine measured inputs in the same form for chapter and individual checks."""
    declarations = {
        key: value for key, value in vars(block).items()
        if key not in {"rst_file", "line_start", "line_end", "active",
                       "extraction"}
    }
    inputs = {
        "schema": 1,
        "declarations": declarations,
        "sources": sources,
        "external_inputs": external,
        "tools": identities,
        "max_columns": max_columns,
        "checker": revision,
    }
    data = json.dumps(inputs, sort_keys=True, ensure_ascii=True)
    return hashlib.sha512(data.encode("utf-8")).hexdigest()


def can_reuse(record, fingerprint: str | None,
              block: blocks.CodeBlock, directory: Path = Path(".")) -> bool:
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
             isinstance(check.logfile, str) and (directory / check.logfile).is_file())
            for name, check in record.checks.items())
    except (OSError, ValueError):
        return False
