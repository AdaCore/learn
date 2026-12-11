#! /usr/bin/env python3

"""Check extracted code examples, one block_info.json record at a time.

The check_block() function runs syntax checking, compilation, execution, and
Ada proof checking according to the block's declarations. An ada-nocheck or
c-nocheck declaration skips the example without opening a check session or
running tools.

Otherwise, a CheckSession object captures the current catalog record before
tool probes and loads earlier results from that catalog, or from standalone
result JSON when no catalog exists. check_block() reuses an outcome only when
its extracted inputs and recorded checking details remain compatible. The
check-code and check-block commands both accept --force to bypass reuse. A
reused failure still makes these commands fail.

check_block() writes diagnostic logs for phases that create them. CheckSession
saves the full result and descriptive summary together in the catalog, then
exports JSON for existing tools. A stale session fails instead of replacing a
newer record's result. Standalone checks save result JSON beside the metadata.
Summaries describe outcomes and do not decide whether a result can be reused.

For a block that is not skipped, check_block() holds a persistent local lock
for the resolved metadata directory across result lookup, tool execution,
cleanup, and publication. It uses a temporary subprocess tool environment
without changing shared tool links or process variables. The lock coordinates
checking of this directory, not source extraction. Interrupted checking does
not guarantee that external tools have stopped or changed files were restored.
"""

# The text above is what argparse prints as this command's help
# description. It is deliberately free of ReST markup and of any layout
# worth preserving: the default help formatter re-wraps a description into a
# single filled paragraph, so a list would arrive as a run-on sentence and
# inline literals would arrive with their backquotes intact.

import argparse
import os
from pathlib import Path
import subprocess as S
from os import path as P
import glob
import re

from . import blocks
from . import cache
from . import inventory
from . import checks
from . import catalog
from . import constants
from . import execution
from . import fmt_utils
from . import toolchain_setup

LOOK_FOR_PREVIOUS_CHECKS = True

verbose: bool = False
all_diagnostics: bool = False
max_columns: int = 0 # no check for max. columns
force_checks: bool = False


class Diag(object):
    def __init__(self,
                 file: str,
                 line: int,
                 col: int,
                 msg: str) -> None:
        self.file: str = file
        self.line: int = line
        self.col: int = col
        self.msg: str = msg

    def __repr__(self) -> str:
        return "{}:{}:{}: {}".format(self.file, self.line, self.col, self.msg)


def required_commands(block: blocks.CodeBlock) -> tuple[str, ...]:
    commands = []
    if block.language in ("ada", "c"):
        commands.append("gcc")
    if block.language == "ada":
        commands.append("gnat")
        if block.project_filename is not None:
            commands.extend(("gprclean", "gnatprove"))
        if block.compile_it:
            commands.append("gprbuild")
        if block.prove_it:
            commands.append("gnatprove")
    return tuple(commands)


def report_diagnostic(event: dict, block: blocks.CodeBlock, all_diagnostics: bool) -> None:
    """Render a fresh or saved diagnostic at the current occurrence's location."""
    kind = event["kind"]
    if kind == "error":
        location = f"at {block.rst_file}:{block.line_start} (code block hash: {block.accumulated_text_hash_short})"
        fmt_utils.error(location, event["message"])
    elif kind == "output":
        print(event["message"])
    elif kind == "diagnostic" or all_diagnostics:
        print(Diag(block.rst_file, block.line_start + event["line"], event["column"], event["message"]))


def check_block(block: blocks.CodeBlock,
                json_file: str,
                verbose: bool = verbose,
                all_diagnostics: bool = all_diagnostics,
                max_columns: int = max_columns,
                force_checks: bool = force_checks,
                reuse_previous: bool | None = None, *,
                defer_inventory_for: Path | None = None) -> bool:
    """Run the checks declared by one extracted code block and report errors.

    The [block description](blocks.py) determines which checks to run. If the
    block has a no-check declaration, this function returns without invoking
    tools or saving a result, even when ``force_checks`` is True. Otherwise,
    the function locks the resolved metadata directory with
    [execution.check_record()](execution.py), obtains a temporary subprocess
    environment from [toolchain_setup.environment()](toolchain_setup.py) and
    delegates checking to [_check_block()](check_code_block.py).

    Saved source accumulation errors are reported before tool setup. The
    requested checks still run with the available sources and keep their
    individual outcomes. The overall result remains a failure and is checked
    fresh on each invocation so diagnostics are reported again. A no-check
    block with this error reports it without running tools or saving a result.

    With a catalog, [inventory.CheckSession](inventory.py) compares the supplied
    declarations with current metadata before the helper probes tool versions
    and computes the checking fingerprint. A saved result with diagnostics
    must pass [cache.can_reuse()](cache.py) before its messages and status can be
    reused. A compatible saved failure reports its diagnostics and returns True. No result, unknown saved times,
    incompatible or incomplete results, or an unavailable input digest cause
    fresh checks. Catalog errors propagate rather than falling back to JSON;
    handled errors while loading standalone JSON instead permit fresh checks.

    Fresh checks start with syntax checking unless ``nosyntax-check`` is
    declared. For Ada and C, this function invokes a compiler. For other
    languages, it records that phase without invoking a compiler. If
    ``ada-syntax-only`` is declared, this function returns after this step. A
    requested build follows even if syntax checking failed, but execution
    requires a successful build with no preceding syntax error. A build that
    fails as expected also prevents execution. Proof checking is independent of
    the build. Finally, the helper checks for unmet expected failures and
    missing required buttons. That final declaration phase also includes any
    wrong-language errors reported for this block.

    Args:
        block (blocks.CodeBlock): The example's declarations and extracted source
            filenames.
        json_file (str): Path to its ``block_info.json`` file. Its directory must
            contain the extracted files. The complete path also identifies the
            metadata bound to the [CheckSession](inventory.py).
        verbose (bool): Print commands, tool versions and paths, and progress.
        all_diagnostics (bool): Print the collected compiler diagnostics at the end
            of a fresh check that continues beyond syntax-only checking, in addition
            to reports made for individual failures.
        max_columns (int): Ada syntax-check line-length limit; zero disables the
            limit. C syntax checking does not use this option.
        force_checks (bool): Run fresh checks instead of reusing a saved result.
            No-check declarations still skip the example.
        reuse_previous (bool, optional): Permit loading a previous result when True.
            False skips loading even when force_checks is False. None uses this
            module's LOOK_FOR_PREVIOUS_CHECKS setting. force_checks still prevents
            reuse when loading is permitted. Fresh results are saved regardless of
            this option.
        defer_inventory_for (Path, optional): The resolved build root whose
            inventory JSON the caller will refresh after parallel checks.
            None keeps immediate inventory exports.

    Returns:
        bool: True when a check, declaration, or source accumulation fails,
        including a reused failure. False when the block passes or is
        skipped without an error. This is an error flag, which
        callers combine across examples.

    Note:
        For a no-check block, the function returns before preparing tools or
        changing cwd. Otherwise, it resolves json_file from the caller's directory
        and restores that directory in a finally clause, including on a reused
        result, syntax-only return, or exception. Its environment is passed to tool
        probes, input identification, and commands without changing the parent
        process's environment or shared selected-tool links. Temporary command links
        exist only during the context managed by toolchain_setup.environment().
        The occurrence lock remains held across result lookup, commands, generated-file
        cleanup, and publication. Waiting has no overall deadline. Locking, environment
        preparation, tool invocation, temporary-link cleanup, and cwd restoration errors
        can propagate. The lock does not coordinate extraction with checking or
        terminate external tools after abrupt process death.

        The function submits fresh or reused [BlockCheck](checks.py) results to
        [CheckSession.save()](inventory.py). With a catalog, the full result
        and descriptive summary are committed together. The result JSON is
        exported when it changes. A reused result keeps its exact saved payload
        and original times.

        At construction, the session captures the source document recorded for
        this metadata path, that source's catalog generation, the digest of its
        metadata bytes, and the [extraction-record fingerprint](inventory.py),
        which identifies saved block declarations and extracted-file digests.
        The generation is a revision number for the source's saved extraction
        entry. The catalog increments it when the entry changes beyond its
        checking summaries. Deleting and recreating the entry also gives it a
        later generation. Before committing a result, the catalog requires
        these four captured values to match the current record and the actual
        metadata bytes to match the recorded digest. For reuse, the session
        also requires the in-memory result's serialized fields and types to
        remain unchanged since loading, and the catalog requires its stored raw
        result to remain unchanged between that load and publication.

        These conflicts and catalog errors propagate. An export error can occur
        after the result and summary have been committed. Compiler output and
        logs can already have changed before any publication failure. For
        no-check blocks, the function saves neither a result nor a summary.

        Without a catalog, standalone result and legacy summary writes are
        separate. Errors starting required tools or writing output also
        propagate.

        The source-checkout [checking
        explanation](../../ARCHITECTURE.md#running-the-requested-checks)
        describes the phases and their relationship to saved results.
    """
    for failure in block.accumulation_failures or ():
        fmt_utils.error(f"at {block.rst_file}:{block.line_start}",
                        f"Source accumulation failed at {block.rst_file}:{failure['line']} "
                        f"during extraction. {failure['message']}")
    if block.no_check:
        if verbose:
            print("Skipping code block at {}:{} (code block hash: {})".format(
                block.rst_file, block.line_start, block.accumulated_text_hash_short))
        return bool(block.accumulation_failures)
    json_file = os.path.abspath(json_file)
    caller_directory = os.getcwd()
    try:
        with execution.check_record(json_file), toolchain_setup.environment(block, required_commands(block)) as env:
            return _check_block(
                block, json_file, verbose, all_diagnostics, max_columns,
                force_checks, env,
                LOOK_FOR_PREVIOUS_CHECKS if reuse_previous is None else reuse_previous,
                defer_inventory_for=defer_inventory_for)
    finally:
        os.chdir(caller_directory)


def _check_block(block: blocks.CodeBlock,
                json_file: str,
                verbose: bool,
                all_diagnostics: bool,
                max_columns: int,
                force_checks: bool,
                env: dict[str, str],
                reuse_previous: bool, *,
                defer_inventory_for: Path | None = None) -> bool:
    """Run one block's checks inside the environment prepared by check_block().

    The public [check_block()](check_code_block.py) holds the occurrence lock
    and supplies block, the absolute json_file path, reporting options,
    max_columns, and force_checks as documented there. env maps
    environment-variable names to values for tool lookup and subprocesses.
    [toolchain_setup.environment()](toolchain_setup.py) supplies it; the caller
    must keep its temporary command links usable for the entire call.
    reuse_previous enables saved-result loading, independently of force_checks,
    which still prevents reuse.

    The helper changes cwd to the metadata directory, loads and saves results
    through [CheckSession](inventory.py), which compares supplied declarations
    with current metadata when a catalog exists. The helper returns True for
    checking or declaration errors, including reused failures, and False
    otherwise. It does not handle the public API's no-check shortcut, restore
    cwd, release the occurrence lock, or close the environment context. Those
    steps are the caller's responsibility. The helper handles certain command
    failures by recording checking outcomes, reporting an error, or treating a
    version as unknown. Unhandled exceptions, including errors starting tools,
    writing files, or publishing results, propagate.
    """

    json_file = os.path.abspath(json_file)

    def run(*run_args):
        if verbose:
            print("Running \"{}\"".format(" ".join(run_args)))
        try:
            command = run_args[0]
            if not P.dirname(command):
                resolved = toolchain_setup.executable(command, env)
                if resolved is None:
                    raise FileNotFoundError("Tool is unavailable: " + command)
                run_args = (resolved, *run_args[1:])
            output = S.check_output(run_args, stderr=S.STDOUT, env=env).decode("utf-8")
            all_output.extend(output.splitlines())
        except S.CalledProcessError as e:
            all_output.extend(e.output.decode("utf-8").splitlines())
            raise e

        return output

    def set_versions():
        versions = []
        for tool in ("gcc", "gnat", "gnatprove", "gprbuild"):
            try:
                versions.append(run(tool, "--version").rstrip())
            except (OSError, S.CalledProcessError):
                versions.append("<unknown>")
        return versions

    def extract_diagnostics(lines):
        diags = []
        r = re.compile(r"(.+?):(\d+):(\d+): (.+)")
        for l in lines:
            m = r.match(l)
            if m:
                f, l, c, t = m.groups()
                diags.append(Diag(f, int(l), int(c), t))
        return diags

    def remove_string(some_text, rem):
        return re.sub(r".*" + rem + r".*\n?","", some_text)

    has_error = False
    loc = "at {}:{} (code block hash: {})".format(
        block.rst_file, block.line_start, block.accumulated_text_hash_short)

    all_output = []

    diagnostics = []

    def report(event):
        diagnostics.append(event)
        report_diagnostic(event, block, all_diagnostics)

    def print_diags(kind="diagnostic"):
        for diag in extract_diagnostics(all_output):
            report({"kind": kind, "line": diag.line, "column": diag.col, "message": diag.msg})

    def print_error(message):
        report({"kind": "error", "message": message})
        print_diags()

    def print_output(output):
        report({"kind": "output", "message": str(output)})

    def cleanup_project(language, project_filename, main_file):
        #
        # Clean-up source-code examples after compilation
        #
        if language == "ada":
            if project_filename is not None:

                try:
                    run("gprclean", "-P", project_filename)
                except S.CalledProcessError as e:
                    out = str(e.output.decode("utf-8"))
                    print_error("Failed to clean-up example")
                    print_output(out)

                try:
                    run("gnatprove", "-P", project_filename, "--clean")
                except S.CalledProcessError as e:
                    out = str(e.output.decode("utf-8"))
                    print_error("Failed to clean-up example (gnatprove --clean)")
                    print_output(out)
        elif language == "c":
            try:
                cmd = ["rm", "-f"] + glob.glob('*.o') + glob.glob('*.gch')
                if main_file is not None:
                    cmd.append(P.splitext(main_file)[0])
                out = run(*cmd)
            except S.CalledProcessError as e:
                print_error("Failed to clean-up example")
                print_output(e.output)

    project_block_dir = os.path.dirname(json_file)
    os.chdir(project_block_dir)

    # A run class names a language, and is honored only for a code block
    # written in it.  Reported rather than passed over: the code block would
    # otherwise be built by nothing and still recorded as a success, which is
    # the one outcome this checker exists to prevent.
    #
    # Carry this declaration error through each return without suppressing a
    # separate valid request to build and run the same code block.
    wrong_language_classes = [
        code_class for code_class in block.classes
        if constants.RUN_CLASS_LANGUAGES.get(code_class) not in (
            None, block.language)]

    check_session = inventory.CheckSession(json_file, expected_block=block,
                                           defer_inventory_for=defer_inventory_for)
    accumulation_error = bool(block.accumulation_failures)
    ref_block_check = None
    if reuse_previous and not accumulation_error:
        try:
            ref_block_check = check_session.load()
        except catalog.CatalogError:
            raise
        except Exception:
            pass

    banners = set_versions()
    gcc_version, gnat_version, gnat_prove_version, gprbuild_version = (
        banner.partition("\n")[0] for banner in banners)
    fingerprint = cache.input_fingerprint(block, max_columns, {
        "gcc": gcc_version, "gnat": gnat_version,
        "gnatprove": banners[2], "gprbuild": gprbuild_version,
    }, env=env)

    if (ref_block_check is not None and ref_block_check.diagnostics is not None and not force_checks and
            cache.can_reuse(ref_block_check, fingerprint, block)):
        has_error = not ref_block_check.status_ok
        if verbose:
            print("Code block {} already checked. Skipping...".format(loc))
        if __name__ == '__main__':  # pragma: no cover
            print("WARNING: Code block {} already checked: use '--force' to re-run the check. Skipping...".format(loc))
        for event in ref_block_check.diagnostics:
            report_diagnostic(event, block, all_diagnostics)
        check_session.save(ref_block_check, fingerprint, reused=True)
        return has_error or bool(wrong_language_classes)

    if verbose:
        print(fmt_utils.header("Checking code block {}".format(loc)))

    if verbose:
        print("GCC version {}".format(gcc_version))
        print("GNAT version {}".format(gnat_version))
        print("GNATprove version {}".format(gnat_prove_version))
        print("GPRbuild version {}".format(gprbuild_version))

        print("GCC: {}".format(toolchain_setup.executable("gcc", env)))
        print("GNAT: {}".format(toolchain_setup.executable("gnat", env)))
        print("GNATprove: {}".format(toolchain_setup.executable("gnatprove", env)))
        print("GPRbuild: {}".format(toolchain_setup.executable("gprbuild", env)))

        print("Specified GNAT version {}".format(block.gnat_version))
        print("Specified GNATprove version {}".format(block.gnatprove_version))
        print("Specified GPRbuild version {}".format(block.gprbuild_version))

    for code_class in wrong_language_classes:
        print_error(f"Wrong language selected for run class '{code_class}'")

    block_check = checks.BlockCheck(text_hash=block.text_hash,
                                   text_hash_short=block.text_hash_short,
                                   accumulated_text_hash=block.accumulated_text_hash,
                                   accumulated_text_hash_short=block.accumulated_text_hash_short,
                                   fingerprint=fingerprint)
    block_check.diagnostics = diagnostics
    block_check.status_ok = True
    if accumulation_error:
        block_check.add_check("ACCUMULATION", checks.CodeCheck(status_ok=False))

    # Syntax check
    if constants.CLASS_NOSYNTAX_CHECK not in block.classes:
        check_error = False

        for source_file in block.source_files:

            try:
                out: str = ""
                if block.language == "ada":
                    commands = ["gcc", "-c", "-gnats", "-gnatyg0-s"]
                    if max_columns > 0:
                        commands.append("-gnatyM" + str(max_columns))
                    out = run(*commands +
                                block.compiler_switches +
                                [source_file])
                elif block.language == "c":
                    out = run("gcc", "-c", source_file)

                if out:
                    print_error("Failed to syntax check example")
                    check_error = True
            except S.CalledProcessError:
                print_error("Failed to syntax check example")
                check_error = True

        code_check = checks.CodeCheck(version=gcc_version,
                                      status_ok=(not check_error))
        block_check.add_check("SYNTAX", code_check)

        if check_error:
            has_error = True

    if block.syntax_only:
        cleanup_project(block.language,
                        block.project_filename,
                        block.project_main_file)
        # Reported above; carried into the result here, because this
        # return comes before the declaration checks that would carry it.
        has_error = has_error or accumulation_error or bool(wrong_language_classes)
        block_check.status_ok = not has_error
        check_session.save(block_check, fingerprint)
        return has_error

    compile_error = False
    prove_error = False
    is_prove_error_class = False

    if block.compile_it:
        check_error = False
        build_returncode = 0

        if block.language == "ada":
            cmdline = None

            try:
                cmdline = ["gprclean", "-P", block.project_filename]
                run(*cmdline)
            except S.CalledProcessError as e:
                out = str(e.output.decode("utf-8"))
                print_error("Failed to clean-up example")
                print_output(out)

            try:
                cmdline = ["gprbuild", "-q", "-P", block.project_filename]
                out = run(*cmdline)

            except S.CalledProcessError as e:
                build_returncode = e.returncode
                if constants.CLASS_ADA_EXPECT_COMPILE_ERROR in block.classes:
                    compile_error = True
                else:
                    print_error("Failed to compile example")
                    print_output(e.output)
                    check_error = True
                out = str(e.output.decode("utf-8"))

            out = remove_string(out, "using project")
            with open("build.log", u"w") as logfile:
                logfile.write(out)

            code_check = checks.CodeCheck(version=gnat_version,
                                          status_ok=(not check_error),
                                          logfile="build.log",
                                          cmdline=str(cmdline),
                                          returncode=build_returncode)

            block_check.add_check("BUILD", code_check)

            if check_error:
                has_error = True

        elif block.language == "c":
            cmdline = None
            try:
                sources = sorted(glob.glob('*.c'))
                if block.project_main_file is not None:
                    cmdline = ["gcc", "-o",
                               P.splitext(block.project_main_file)[0]] + sources
                else:
                    # A compile button asks for a compile and not a link, and
                    # a block that is not also run has no main file resolved
                    # for it -- it may hold no main at all.  Compiling without
                    # linking is what was asked for, and needs no name for an
                    # executable that is not being produced.
                    cmdline = ["gcc", "-c"] + sources
                out = run(*cmdline)
            except S.CalledProcessError as e:
                build_returncode = e.returncode
                if constants.CLASS_C_EXPECT_COMPILE_ERROR in block.classes:
                    compile_error = True
                else:
                    print_error("Failed to compile example")
                    print_output(e.output)
                    check_error = True
                out = str(e.output.decode("utf-8"))
            with open("build.log", u"w") as logfile:
                logfile.write(out)

            code_check = checks.CodeCheck(version=gcc_version,
                                          status_ok=(not check_error),
                                          logfile="build.log",
                                          cmdline=str(cmdline),
                                          returncode=build_returncode)

            block_check.add_check("BUILD", code_check)

            if check_error:
                has_error = True

        if not compile_error and not has_error and block.run_it:
            check_error = False
            cmdline = None
            run_attempted = False

            if block.language == "ada":
                run_attempted = True
                try:
                    assert block.project_main_file is not None
                    cmdline = ["./{}".format(P.splitext(block.project_main_file)[0])]
                    out = run(*cmdline)

                    if constants.CLASS_ADA_RUN_EXPECT_FAILURE in block.classes:
                        print_error("Running of example should have failed")
                        check_error = True

                except S.CalledProcessError as e:
                    if constants.CLASS_ADA_RUN_EXPECT_FAILURE in block.classes:
                        if verbose:
                            print("Running of example expectedly failed")
                    else:
                        print_error("Running of example failed")
                        check_error = True

                    out = str(e.output.decode("utf-8"))
                except FileNotFoundError as e:
                    print_error("Running of example failed: "
                                     "no executable to run")
                    check_error = True
                    out = str(e)

                with open("run.log", u"w") as logfile:
                    logfile.write(out)

            elif block.language == "c":
                run_attempted = True
                try:
                    assert block.project_main_file is not None
                    cmdline = ["./{}".format(P.splitext(block.project_main_file)[0])]
                    out = run(*cmdline)

                    if constants.CLASS_C_RUN_EXPECT_FAILURE in block.classes:
                        print_error("Running of example should have failed")
                        check_error = True

                except S.CalledProcessError as e:
                    if constants.CLASS_C_RUN_EXPECT_FAILURE in block.classes:
                        if verbose:
                            print("Running of example expectedly failed")
                    else:
                        print_error("Running of example failed")
                        check_error = True
                    out = str(e.output.decode("utf-8"))
                except FileNotFoundError as e:
                    print_error("Running of example failed: "
                                     "no executable to run")
                    check_error = True
                    out = str(e)

                with open("run.log", u"w") as logfile:
                    logfile.write(out)

            # Only a language the checker actually runs gets a RUN phase.
            # Recording one for any other language claimed a successful run
            # of a command that was never built, naming a log file that was
            # never written.
            if run_attempted:
                code_check = checks.CodeCheck(status_ok=(not check_error),
                                              logfile="run.log",
                                              cmdline=str(cmdline))

                block_check.add_check("RUN", code_check)

            if check_error:
                has_error = True

    if block.prove_it:
        check_error = False

        if block.language == "ada":

            is_prove_error_class = any(c in [constants.CLASS_ADA_EXPECT_PROVE_ERROR,
                                constants.CLASS_ADA_EXPECT_COMPILE_ERROR,
                                constants.CLASS_ADA_RUN_EXPECT_FAILURE]
                        for c in block.classes)
            extra_args = []

            if 'prove_flow' in block.buttons \
                or constants.CLASS_ADA_PROVE_FLOW in block.classes:
                extra_args = ["--mode=flow"]
            elif 'prove_flow_report_all' in block.buttons \
                or constants.CLASS_ADA_PROVE_FLOW_REPORT_ALL in block.classes:
                extra_args = ["--mode=flow", "--report=all"]
            elif 'prove_report_all' in block.buttons \
                or constants.CLASS_ADA_PROVE_REPORT_ALL in block.classes:
                extra_args = ["--report=all"]

            # Default switches for GNATprove 14 and above
            line = ["gnatprove", "-P", block.spark_project_filename,
                    "--checks-as-errors=on", "--level=0",
                    "--function-sandboxing=off", "--output=oneline"]
            measured_version = re.search(r"\b([1-9]\d*)\.\d+", gnat_prove_version)
            legacy_prover = (measured_version.group(1) == "12" if measured_version is not None
                             else toolchain_setup.version(block, "gnatprove").startswith("12"))
            if legacy_prover:
                line = ["gnatprove", "-P", block.spark_project_filename,
                        "--checks-as-errors", "--level=0",
                        "--no-axiom-guard", "--output=oneline"]

            line.extend(extra_args)

            proof_command = ["gnatprove", "-P", block.spark_project_filename, "--clean"]
            try:
                run(*proof_command)
                proof_command = line
                out = run(*proof_command)
            except S.CalledProcessError as e:
                if proof_command != line:
                    print_error("Failed to clean proof products before proving example")
                    check_error = True
                    fingerprint = None
                    block_check.fingerprint = None
                elif is_prove_error_class:
                    prove_error = True
                else:
                    print_error("Failed to prove example")
                    print_output(e.output)
                    check_error = True
                out = str(e.output.decode("utf-8"))

            out = remove_string(out, "Summary logged in")
            with open("prove.log", u"w") as logfile:
                logfile.write(out)

            version_report = banners[2] if gnat_prove_version not in ("", "<unknown>") else None
            code_check = checks.CodeCheck(version=gnat_prove_version,
                                          version_report=version_report,
                                          status_ok=(not check_error),
                                          logfile="prove.log",
                                          cmdline=str(proof_command))

            block_check.add_check("PROVE", code_check)

        else:
            print_error("Wrong language selected for prove button")
            check_error = True

            code_check = checks.CodeCheck(status_ok=(not check_error))
            block_check.add_check("PROVE", code_check)

        if check_error:
            has_error = True


    check_error = False

    if len(block.buttons) == 0:
        print_error("Expected at least 'no_button' indicator, got none!")
        check_error = True

    if ((block.gnat_version[0] == 'selected' or
         block.gnatprove_version[0] == 'selected' or
         block.gprbuild_version[0] == 'selected') and
        block.buttons != ['no']):
        print_error("Only 'no_button' is allowed when selecting a specific toolchain!")
        check_error = True

    if constants.CLASS_ADA_EXPECT_COMPILE_ERROR in block.classes:
        if (not (any(b in ['compile', 'run'] for b in block.buttons) or
                 any(c in [constants.CLASS_ADA_COMPILE,
                           constants.CLASS_ADA_RUN]
                     for c in block.classes))):
            print_error("Expected compile or run button/class, got none!")
            check_error = True
        if not compile_error:
            print_error("Expected compile error, got none!")
            check_error = True

    # The C spelling is checked on its own rather than beside the Ada one,
    # because only this half of the pair was missing: a C block declaring an
    # expected compile error that compiled cleanly was reported as a success.
    # The compile step sets the same flag for either language, so the test
    # for an expectation that went unmet is the same test.
    if constants.CLASS_C_EXPECT_COMPILE_ERROR in block.classes:
        if not compile_error:
            print_error("Expected compile error, got none!")
            check_error = True

    if constants.CLASS_ADA_EXPECT_PROVE_ERROR in block.classes:
        if not block.prove_it:
            print_error("Expected prove button, got none!")
            check_error = True

    if block.prove_it:
        if is_prove_error_class and not prove_error:
            print_error("Expected prove error, got none!")
            check_error = True

    if (any (c in [constants.CLASS_ADA_RUN_EXPECT_FAILURE,
                   constants.CLASS_ADA_NORUN]
                for c in block.classes)
        and not ('run' in block.buttons or
                 constants.CLASS_ADA_RUN in block.classes)):
        print_error("Expected run button, got none!")
        check_error = True

    # Include the class errors reported above in the saved button check.
    if wrong_language_classes:
        check_error = True

    code_check = checks.CodeCheck(status_ok=(not check_error))

    block_check.add_check("BUTTONS", code_check)

    has_error = has_error or check_error or accumulation_error
    if not has_error and verbose:
        fmt_utils.simple_success("SUCCESS")

    cleanup_project(block.language,
                    block.project_filename,
                    block.project_main_file)

    print_diags("all-diagnostics")

    block_check.status_ok = not has_error
    check_session.save(block_check, fingerprint)

    return has_error


def check_code_block_json(json_file: str) -> bool:
    """Load one block record, check it, and return whether the attempt failed.

    Args:
        json_file (str): Path to the block-info file; a relative path uses
            the caller's working directory. Its directory holds the sources
            and generated project files.

    The function calls [check_block()](check_code_block.py) with this module's
    verbose, all_diagnostics, max_columns, and force_checks settings. A loaded
    inactive block is checked with a warning. It returns the checking error
    flag, or True after reporting missing metadata or OSError, ValueError, or
    TypeError during loading, checking, result publication, or export. Other errors
    propagate.

    A finally clause restores the caller's working directory; a failure there
    propagates. The called check_block() manages its temporary tool environment.
    Handled errors from environment preparation or cleanup are reported as checking
    failures. The catalog commits the result and summary together, but JSON
    exports, compiler output, and log writes are separate. A reported failure can
    occur after the catalog has committed a result. Standalone result and legacy
    summary writes are also separate.
    """

    caller_directory = os.getcwd()
    b = None
    try:
        b = blocks.CodeBlock.from_json_file(json_file)
        if b is None:
            print("ERROR: Could not load block info from {}".format(json_file))
            return True
        if not b.active:
            print("WARNING: Block is deactivated. Checking it nevertheless...")
        return check_block(b, json_file, verbose,
                           all_diagnostics, max_columns, force_checks)
    except (OSError, ValueError, TypeError) as error:
        fmt_utils.error(json_file, str(error))
        return True
    finally:
        os.chdir(caller_directory)

if __name__ == "__main__":  # pragma: no cover
    # prog is the name this command is installed under. Without it,
    # argparse advertises the module path instead, which is not what a
    # user types, and which is long enough to distort the usage line.
    parser = argparse.ArgumentParser(prog='check-block',
                                     description=__doc__)
    parser.add_argument('json_files', type=str, nargs="+",
                        help="The JSON file for each code block")
    parser.add_argument('--verbose', '-v', action='store_true',
                        help='Show more information')
    parser.add_argument('--all-diagnostics', '-A', action='store_true')
    parser.add_argument('--max-columns', type=int, default=0)
    parser.add_argument('--force', '-f', action='store_true',
                        help="Force checks even if previous check exists.")

    args = parser.parse_args()

    verbose = args.verbose
    all_diagnostics = args.all_diagnostics
    max_columns = args.max_columns
    force_checks = args.force

    has_error = False

    for f in args.json_files:
        check_error = check_code_block_json(f)
        if check_error:
            has_error = True

    exit(has_error)
