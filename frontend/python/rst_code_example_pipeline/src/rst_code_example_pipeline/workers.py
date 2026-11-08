from __future__ import annotations

import argparse
from contextlib import redirect_stderr, redirect_stdout
import copy
from dataclasses import dataclass
import io
import json
import os

from . import blocks
from . import check_code_block
from . import extraction_cache
from . import fmt_utils
from . import toolchain_info


@dataclass(frozen=True)
class CheckOptions:
    verbose: bool = False
    all_diagnostics: bool = False
    max_columns: int = 0
    force_checks: bool = False
    reuse_previous: bool = True
    configuration: str = ""


@dataclass(frozen=True)
class CheckResult:
    has_error: bool
    storage_error: bool
    stdout: str
    stderr: str


def positive_jobs(value: str) -> int:
    try:
        jobs = int(value)
    except ValueError as error:
        raise argparse.ArgumentTypeError("jobs must be a positive integer") from error
    if jobs < 1:
        raise argparse.ArgumentTypeError("jobs must be a positive integer")
    return jobs


def capture_options(verbose: bool, all_diagnostics: bool, max_columns: int,
                    force_checks: bool, reuse_previous: bool) -> CheckOptions:
    return CheckOptions(verbose, all_diagnostics, max_columns, force_checks,
                        reuse_previous, json.dumps(extraction_cache.configuration(), sort_keys=True))


def check_record(block: blocks.CodeBlock, json_file: str,
                 options: CheckOptions) -> CheckResult:
    output, errors = io.StringIO(), io.StringIO()
    caller_directory = os.getcwd()
    previous_paths = dict(toolchain_info.TOOLCHAIN_PATH)
    previous_defaults = dict(toolchain_info.DEFAULT_VERSION)
    previous_versions = copy.deepcopy(toolchain_info.TOOLCHAINS)
    has_error = storage_error = False
    with redirect_stdout(output), redirect_stderr(errors):
        try:
            if options.configuration:
                configuration = json.loads(options.configuration)
                toolchain_info.TOOLCHAIN_PATH.clear()
                toolchain_info.TOOLCHAIN_PATH.update(configuration["paths"])
                toolchain_info.DEFAULT_VERSION.clear()
                toolchain_info.DEFAULT_VERSION.update(configuration["defaults"])
                toolchain_info.TOOLCHAINS.clear()
                toolchain_info.TOOLCHAINS.update(configuration["versions"])
            has_error = check_code_block.check_block(
                block, json_file, options.verbose, options.all_diagnostics,
                options.max_columns, options.force_checks, options.reuse_previous)
        except (Exception, SystemExit, KeyboardInterrupt) as error:
            fmt_utils.error(json_file, type(error).__name__ + ": " + str(error))
            has_error = storage_error = True
        finally:
            os.chdir(caller_directory)
            toolchain_info.TOOLCHAIN_PATH.clear()
            toolchain_info.TOOLCHAIN_PATH.update(previous_paths)
            toolchain_info.DEFAULT_VERSION.clear()
            toolchain_info.DEFAULT_VERSION.update(previous_defaults)
            toolchain_info.TOOLCHAINS.clear()
            toolchain_info.TOOLCHAINS.update(previous_versions)
    return CheckResult(has_error, storage_error, output.getvalue(), errors.getvalue())
