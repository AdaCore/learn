from __future__ import annotations

import hashlib
import json
from pathlib import Path
import shutil

from . import blocks
from . import constants


def input_fingerprint(block: blocks.CodeBlock, max_columns: int,
                      versions: dict[str, str]) -> str | None:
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
        executable = shutil.which(tool)
        if not version or version == "<unknown>" or executable is None:
            return None
        identities[tool] = (str(Path(executable).resolve()), version)

    declarations = {
        key: value for key, value in vars(block).items()
        if key not in {"rst_file", "line_start", "line_end", "active"}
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
        sources = {name: hashlib.sha256(Path(name).read_bytes()).hexdigest()
                   for name in sorted(names)}
        package = Path(__file__).parent
        revision = {
            name: hashlib.sha256((package / name).read_bytes()).hexdigest()
            for name in ("cache.py", "check_code_block.py", "checks.py", "constants.py")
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
    return hashlib.sha256(data.encode("utf-8")).hexdigest()


def can_reuse(record, fingerprint: str | None,
              block: blocks.CodeBlock) -> bool:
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
