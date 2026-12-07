
"""Run scheduled block checks in spawned processes and return their diagnostics.

[check_projects.check_projects()](check_projects.py) uses these importable
functions when jobs is greater than one. It sends a block, its metadata path,
and [CheckOptions](workers.py) to each task. The worker installs the copied
configuration in its own process, calls the public checking API, and returns
[CheckResult](workers.py). The parent emits those results in scheduled order.
The default jobs=1 route calls the checking function inline instead.

The worker does not coordinate extraction, terminate external process trees, or
undo already saved outcomes. See the optional source-checkout [parallel
explanation](../../ARCHITECTURE.md#checking-independent-examples-in-parallel)
for scheduling, output, and interruption behavior.
"""

from __future__ import annotations

import argparse
from contextlib import redirect_stderr, redirect_stdout
import copy
from dataclasses import dataclass
import io
import json
import os
from pathlib import Path

from . import blocks
from . import check_code_block
from . import extraction_cache
from . import fmt_utils
from . import toolchain_info


@dataclass(frozen=True)
class CheckOptions:
    """Carry checking options and copied toolchain configuration into a worker.

    The [frozen
    dataclass](https://docs.python.org/3/library/dataclasses.html#frozen-instances)
    prevents ordinary field assignment after construction. Its simple values
    can be sent to a spawned process without relying on inherited module
    globals. Direct construction stores the supplied fields without validating
    them.

    Attributes:
        verbose (bool): Print commands, versions, and progress. Defaults to False.
        all_diagnostics (bool): Print collected compiler diagnostics after a fresh
            check that continues beyond syntax-only checking. Defaults to False.
        max_columns (int): Ada syntax-check line-length limit; zero disables it.
        force_checks (bool): Prevent saved-result reuse. Defaults to False.
        reuse_previous (bool): Permit loading a saved result. Defaults to True;
            force_checks still prevents reuse of a loaded result.
        configuration (str): JSON from [capture_options()](workers.py), containing
            paths, defaults, and version lists from [toolchain_info](toolchain_info.py).
            The empty default leaves the receiving process's configuration in use.
        defer_inventory_for (Path): Resolved build root whose inventory JSON the
            parent refreshes at the end of checking. None keeps immediate exports.
    """
    verbose: bool = False
    all_diagnostics: bool = False
    max_columns: int = 0
    force_checks: bool = False
    reuse_previous: bool = True
    configuration: str = ""
    defer_inventory_for: Path | None = None


@dataclass(frozen=True)
class CheckResult:
    """Return one attempted check's error flags and separately captured streams.

    Attributes:
        has_error (bool): True when checking returned a failure or the worker
            handled an exception, SystemExit, or KeyboardInterrupt.
        storage_error (bool): True for those handled exceptions or interruptions.
            The parent uses this broader failure flag to suppress selection refresh;
            this flag remains False when checking returns a failure result without
            raising an exception.
        stdout (str): Text captured from standard output during this task.
        stderr (str): Text captured from standard error during this task.

    Each stream retains its own text order. Their original cross-stream
    interleaving is not preserved. This frozen dataclass stores supplied values
    without validation; [check_record()](workers.py) constructs the normal
    worker results.
    """
    has_error: bool
    storage_error: bool
    stdout: str
    stderr: str


def positive_jobs(value: str) -> int:
    """Convert command-line text to a positive integer worker count.

    value is passed to int(). A conversion ValueError, zero, or a negative
    result raises
    [argparse.ArgumentTypeError](https://docs.python.org/3/library/argparse.html#argparse.ArgumentTypeError).
    The function returns the positive count without creating workers. It sets
    no default; each command supplies its own default of one. Other input
    errors can propagate if this helper is called outside its command-line text
    contract.
    """
    try:
        jobs = int(value)
    except ValueError as error:
        raise argparse.ArgumentTypeError("jobs must be a positive integer") from error
    if jobs < 1:
        raise argparse.ArgumentTypeError("jobs must be a positive integer")
    return jobs


def capture_options(verbose: bool, all_diagnostics: bool, max_columns: int,
                    force_checks: bool, reuse_previous: bool, *,
                    defer_inventory_for: Path | None = None) -> CheckOptions:
    """Return checking flags and a serialized copy of current toolchain
    configuration.

    The arguments have the meanings of the corresponding
    [CheckOptions](workers.py) attributes. The function copies configuration through
    [extraction_cache.configuration()](extraction_cache.py) and serializes its
    paths, defaults, and version lists as sorted-key JSON. That helper
    initializes configuration if needed; configuration and serialization errors
    propagate. The payload contains no open catalog connection or tool
    subprocess.
    """
    return CheckOptions(verbose, all_diagnostics, max_columns, force_checks,
                        reuse_previous, json.dumps(extraction_cache.configuration(), sort_keys=True),
                        defer_inventory_for=defer_inventory_for)


def check_record(block: blocks.CodeBlock, json_file: str,
                 options: CheckOptions) -> CheckResult:
    """Check one scheduled block and return its error flags and captured
    diagnostics.

    Args:
        block (blocks.CodeBlock): Copied [block declarations](blocks.py) selected
            by the parent. The parent filters inactive blocks before scheduling.
        json_file (str): Its metadata path. The parent supplies a resolved absolute
            filename; a direct relative argument uses this process's current directory.
        options (CheckOptions): Reporting, checking, reuse, and configuration values.

    The function saves the current cwd and [toolchain_info](toolchain_info.py)
    mappings. With nonempty options.configuration it decodes and temporarily
    installs the supplied paths, defaults, and version lists in this process.
    It redirects standard output and error to separate text buffers, then calls
    [check_code_block.check_block()](check_code_block.py) with explicit flags.
    That API manages the occurrence lock and tool environment. When a catalog
    exists, its [CheckSession](inventory.py) also compares the supplied block's
    serialized fields with current metadata before tool probes; standalone
    checking does not perform this additional catalog comparison.

    If checking returns a failure result, this function sets has_error. If it
    catches Exception, SystemExit, or KeyboardInterrupt during configuration or
    checking, it also sets storage_error and produces a diagnostic. The
    function returns [CheckResult](workers.py) after attempting to restore cwd
    and the previous configuration in a finally clause. Restoration failures
    can propagate instead of returning a result. Completed publications remain;
    the function neither rolls back files nor terminates any external process
    tree left alive after interruption.
    """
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
                options.max_columns, options.force_checks, options.reuse_previous,
                defer_inventory_for=options.defer_inventory_for)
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
