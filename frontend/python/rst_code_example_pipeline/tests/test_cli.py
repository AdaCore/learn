"""
End-to-end tests for the command-line entry points.

Every other test in this suite calls the package's functions directly.  These
run the installed commands -- extract-code, check-code and check-block -- as
real processes over a small course directory, and look at what a script
driving them can see: the exit status, and the message that explains it.  That
is the contract the package README sets out under "Exit status", and it is
what a build gates on; nothing else in the suite goes near it.

Covers:
- a course whose one example builds and runs: extract-code and check-code both
  succeed, and what the example printed is there in the run log afterwards
- the same course with the example broken: check-code fails, and says which
  name the compiler could not resolve
- check-block over a single extracted example: success for one that builds,
  failure for one that does not, and failure -- with a message rather than a
  crash -- for a block info file that is missing, and for one that is present
  and unusable
- check-block over a single extracted example declared as expecting a compile
  error whose source compiles: the run fails, says the declared error never
  arrived, and the run log shows the example really was built and run.  Both
  languages, since the same declaration is written in both and each is looked
  for separately
- check-block over a single extracted example tagged with a run class naming
  the other language: the run fails and names the class the author has to fix.
  Both directions, and with the control of the same example tagged with its own
  language's class, which checks out.  This is the level at which the claim
  that the report *fails* the run can be made at all: the exit status is set
  outside every function the rest of the suite calls
- check-code over a build directory holding a block info file it has to drop:
  one that cannot be read, and one that names no project.  Each fails the run
  rather than reporting success over an example nothing looked at, and an
  unreadable one among several does not cost the others their check
- extract-code over a course whose block names no project: the run fails and
  no block info file is written at all, which is why a block naming no project
  is only reachable from a file written or edited by hand
- extract-code over a course whose block record was damaged since the last run:
  the record is rebuilt, a warning names it as rebuilt, the run still succeeds,
  and a check-code run over the rebuilt record still builds and runs the
  example
- extract-code over a build directory in which the block record's name is held
  by a directory: the run succeeds without a traceback, the block directory is
  extracted again, and the record is a readable file once more
- the command lines the README says are rejected: naming neither a build
  directory nor a project list fails, and an unknown switch is rejected
  outright with the distinct status argument parsing uses

NOTE: a command that gets as far as checking an example runs the Ada
toolchain over it, so those tests carry the `toolchain` marker.  The tests
that stop at argument handling, and the one that stops at an unreadable block
info file, never reach a compiler and carry no marker.

The commands under test are the console scripts the package installs, so they
must be on PATH -- which they are wherever the package is installed, the same
condition that lets the rest of the suite import it.
"""
import json
import pathlib
import shutil
import subprocess

import pytest

from rst_code_example_pipeline import blocks, checks, inventory
from rst_code_example_pipeline import constants
from rst_code_example_pipeline import toolchain_info

from .process_helpers import run_process
from .catalog_helpers import legacy_store, replace_saved_result
from .toolchain_fixtures import PROCESS_SUPPORT, configured_tool_environment

WARM_CHECK_MESSAGE = "already checked"
BUILD_DIRECTORY = "build"

# A complete Ada example that announces itself when it runs.  The course
# below asks for a run, so a check that reports success has to have built the
# example, executed it, and recorded what it printed -- rather than merely not
# failing, which is what a command that checked nothing at all also does.
RUN_OUTPUT = "the example ran"

WORKING_ADA_BODY = """\
with Ada.Text_IO; use Ada.Text_IO;
procedure Main is
begin
   Put_Line ("{}");
end Main;""".format(RUN_OUTPUT)

# A name nothing declares, so the build has to fail on it and the compiler has
# to say so -- which is how a failing run is told apart from one that failed
# for some unrelated reason.
MISSING_NAME = "No_Such_Procedure"

# Syntactically valid, so it chops and passes the syntax check, but it calls
# something that does not exist.
BROKEN_ADA_BODY = """\
procedure Main is
begin
   {};
end Main;""".format(MISSING_NAME)

# The C counterpart, for the one test whose subject is a C example.  A C block
# names its own source on a leading marker line rather than having it chopped
# out, so the file name is part of the body here and is also what the
# directive declares as the main.
C_RUN_OUTPUT = "the C example ran"

C_MAIN = "main.c"

WORKING_C_BODY = """\
!{}
#include <stdio.h>

int main(void)
{{
   printf("{}\\n");
   return 0;
}}""".format(C_MAIN, C_RUN_OUTPUT)


# The declaration is wider than 50 columns and fits within 80. Both limits
# are exercised against the same source so cache reuse cannot mask the check.
COLUMN_LIMIT_ADA_BODY = """\
procedure Main is
   Message : constant String := "a declaration wider than fifty columns";
begin
   null;
end Main;"""


def _write_course(directory, project: str, body: str,
                  classes: str | None = None,
                  language: str = "ada", main: str = "main.adb",
                  button: str = "run_button"):
    """Write a one-block RST file the way a course author would, and return
    its name relative to the directory holding it.

    ``classes`` is the ``:class:`` line an author adds to declare what the
    example is for -- omitted entirely when there is none, so the common case
    stays the directive a course really carries.

    ``language`` and ``main`` are the other two things the directive declares.
    They default to the Ada example nearly every test here uses, so that the
    call sites reading as a course of Ada say so by not mentioning it.

    ``button`` is the indicator the directive carries.  It defaults to the
    run button nearly every test here wants; a test whose subject is an
    example that nothing builds asks for ``no_button`` instead.
    """
    indented = "\n".join("   " + line for line in body.splitlines())
    declared = "" if classes is None else "   :class: {}\n".format(classes)
    (directory / "course.rst").write_text(
        ".. code:: {} project={} main={} {}\n"
        "{}"
        "\n"
        "{}\n"
        "\n"
        "Explanatory paragraph.\n".format(language, project, main, button,
                                          declared, indented))
    return "course.rst"


def _run(command: str, *arguments: str, cwd, env=None) -> subprocess.CompletedProcess:
    """Run an installed command with bounded process-group cleanup."""
    return run_process([command, *arguments], cwd=cwd, env=env)


def _extract(cwd, project: str, body: str,
             classes: str | None = None,
             language: str = "ada",
             main: str = "main.adb",
             button: str = "run_button") -> subprocess.CompletedProcess:
    """Extract a one-block course into a build directory below ``cwd``."""
    rst_file = _write_course(cwd, project, body, classes, language, main,
                             button)
    return _run("extract-code", "--build-dir", BUILD_DIRECTORY, rst_file, cwd=cwd)


def _the_extracted_block(cwd) -> str:
    """The block info file the extraction step wrote, of which there is one.

    The extraction step keeps a staging copy of the sources alongside the
    per-block directory, and only the latter holds a block info file.
    """
    written = sorted((cwd / BUILD_DIRECTORY).rglob(constants.BLOCK_INFO_FILENAME))
    assert len(written) == 1, \
        "expected the extraction step to write exactly one block info " \
        "file, got {}".format([str(path) for path in written])
    return str(written[0])


def _write_course_of_several_blocks(directory, project: str,
                                    outputs: list[str]) -> str:
    """Write a course of several examples, each announcing itself with its
    own line, and return its name relative to the directory.

    Each example gets a project of its own, so that one of them being
    unreadable cannot be said to have taken its neighbors down with it merely
    by sharing a directory.  Distinct output then makes each block's run log
    identifiable, which is what lets a test say which examples were checked.
    """
    blocks_rst = []
    for number, output in enumerate(outputs, start=1):
        body = WORKING_ADA_BODY.replace(RUN_OUTPUT, output)
        indented = "\n".join("   " + line for line in body.splitlines())
        blocks_rst.append(
            ".. code:: ada project={}{} main=main.adb run_button\n"
            "\n"
            "{}\n"
            "\n"
            "Explanatory paragraph.\n".format(project, number, indented))
    (directory / "course.rst").write_text("\n".join(blocks_rst))
    return "course.rst"


def _the_extracted_blocks(cwd) -> list:
    """Every block info file the extraction step wrote, in a stable order."""
    return sorted((cwd / BUILD_DIRECTORY).rglob(constants.BLOCK_INFO_FILENAME))


def _block_info_files_written(cwd) -> list:
    """Every block info file below the build directory, or none if the
    extraction step did not get as far as making one."""
    build = cwd / BUILD_DIRECTORY
    return _the_extracted_blocks(cwd) if build.is_dir() else []


def _a_block_record_naming_no_project(directory) -> str:
    """Write a well-formed block record that names no project.

    The extraction step refuses to write one -- it stops the whole run on a
    code block with no project name before writing anything -- so this state
    only exists in a file written or edited by hand.  It is produced through
    the package's own writer so that the record is right in every respect
    except the one under test, and lands under the name the check looks for
    without that name being restated here.
    """
    if not toolchain_info.DEFAULT_VERSION:
        toolchain_info.init_toolchain_info()

    versions = toolchain_info.DEFAULT_VERSION
    block = blocks.CodeBlock(
        rst_file="course.rst",
        line_start=1,
        line_end=5,
        text="procedure Main is begin null; end Main;",
        language="ada",
        project=None,
        main_file=None,
        gnat_version=["default", versions["gnat"]],
        gnatprove_version=["default", versions["gnatprove"]],
        gprbuild_version=["default", versions["gprbuild"]],
        compiler_switches=[],
        classes=["ada-nocheck"],
        manual_chop=False,
        buttons=["no"],
    )
    directory.mkdir(parents=True, exist_ok=True)
    written = str(directory / constants.BLOCK_INFO_FILENAME)
    block.to_json_file(written)
    return written


def _the_run_log(cwd) -> str:
    """What the example printed when it was run, of which there is one.

    A run writes its output beside the example rather than to the command's
    own output, so reading it back is the only way to tell a course that
    really ran something from one that reported success over nothing.
    """
    written = sorted((cwd / BUILD_DIRECTORY).rglob("run.log"))
    assert len(written) == 1, \
        "expected the check to write exactly one run log, got {}".format(
            [str(path) for path in written])
    return written[0].read_text()


# ---------------------------------------------------------------------------
# A course whose examples all build
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestCourseThatChecksOut:
    def test_extract_and_check_both_succeed(self, tmp_path):
        """A course whose one example builds and runs must be extracted and
        checked without either command reporting a failure.

        The status alone cannot tell success apart from having checked
        nothing, which the package README warns is possible, so the output the
        example printed is asserted as well: it can only be there if the block
        was extracted, built and executed.
        """
        extracted = _extract(tmp_path, "CliCourseGood", WORKING_ADA_BODY)
        assert extracted.returncode == 0, \
            "extracting a well-formed course must succeed: {}".format(
                extracted.stdout)

        checked = _run("check-code", "--build-dir", BUILD_DIRECTORY, cwd=tmp_path)
        assert checked.returncode == 0, \
            "checking a course whose example builds must succeed: {}".format(
                checked.stdout)

        assert RUN_OUTPUT in _the_run_log(tmp_path), \
            "a course reported as checked must have run its example, and the "\
            "run log is where what it printed ends up"


# ---------------------------------------------------------------------------
# A course with one example that does not build
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestCourseWithABrokenExample:
    def test_check_code_fails_and_says_why(self, tmp_path):
        """A course with one example that does not build must be extracted
        without complaint -- the block is well-formed, it just does not
        compile -- and then fail the check.

        The message is asserted as well as the status, so that a run which
        fails because the course fixture itself is wrong cannot be mistaken
        for the failure the test is about.
        """
        extracted = _extract(tmp_path, "CliCourseBroken", BROKEN_ADA_BODY)
        assert extracted.returncode == 0, \
            "the course must extract cleanly, or the check that follows is " \
            "not failing on the example: {}".format(extracted.stdout)

        checked = _run("check-code", "--build-dir", BUILD_DIRECTORY, cwd=tmp_path)
        assert checked.returncode == 1, \
            "checking a course with an example that does not build must " \
            "fail: {}".format(checked.stdout)
        assert MISSING_NAME in checked.stdout, \
            "the failure must name what the compiler could not resolve: " \
            "{}".format(checked.stdout)


# ---------------------------------------------------------------------------
# A single extracted example
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestCheckingASingleBlock:
    def test_a_block_that_builds_succeeds(self, tmp_path):
        """check-block on one previously extracted example that builds must
        succeed."""
        assert _extract(tmp_path, "CliBlockGood",
                        WORKING_ADA_BODY).returncode == 0
        checked = _run("check-block", "--force", _the_extracted_block(tmp_path),
                       cwd=tmp_path)
        assert checked.returncode == 0, \
            "checking one example that builds must succeed: {}".format(
                checked.stdout)

    def test_a_block_that_does_not_build_fails(self, tmp_path):
        """check-block on one previously extracted example that does not
        build must fail, and name what the compiler could not resolve."""
        assert _extract(tmp_path, "CliBlockBroken",
                        BROKEN_ADA_BODY).returncode == 0
        checked = _run("check-block", "--force", _the_extracted_block(tmp_path),
                       cwd=tmp_path)
        assert checked.returncode == 1, \
            "checking one example that does not build must fail: {}".format(
                checked.stdout)
        assert MISSING_NAME in checked.stdout, \
            "the failure must name what the compiler could not resolve: " \
            "{}".format(checked.stdout)

    def test_a_block_expecting_a_compile_error_that_compiles_fails(
            self, tmp_path):
        """check-block on an example declared as expecting a compile error,
        whose source compiles, must fail and say the error never arrived.

        This is the check the package exists to perform, seen from where a
        build sees it: the example is marked "this must not compile", the
        compiler accepts it anyway, and the only thing standing between that
        and a green build is this command's exit status.  Driven through the
        installed command rather than in process, because an author's class
        has to survive the RST source, the extraction step and the exit-status
        contract to have any effect at all.
        """
        assert _extract(tmp_path, "CliBlockExpectErrorThatCompiles",
                        WORKING_ADA_BODY,
                        "ada-expect-compile-error").returncode == 0
        checked = _run("check-block", "--force", _the_extracted_block(tmp_path),
                       cwd=tmp_path)
        assert checked.returncode == 1, \
            "checking an example that declares a compile error it does not " \
            "produce must fail: {}".format(checked.stdout)
        assert "Expected compile error, got none!" in checked.stdout, \
            "the failure must say that the declared compile error never " \
            "arrived: {}".format(checked.stdout)
        assert RUN_OUTPUT in _the_run_log(tmp_path), \
            "the example must really have been built and run, or the " \
            "expectation was left unmet by nothing having happened"

    def test_a_c_block_expecting_a_compile_error_that_compiles_fails(
            self, tmp_path):
        """check-block on a C example declared as expecting a compile error,
        whose source compiles, must fail and say the error never arrived.

        The C spelling of the test above, seen from the same place: the two
        languages end at the same report, and only the Ada one used to be
        made.  A C example marked "this must not compile" that the compiler
        accepted left the command at status zero with nothing printed, so a
        build gating on the status was told the course checked out over an
        example asserting something untrue about the language.  Driven
        through the installed command for the same reason its Ada twin is:
        the author's class has to survive the RST source, the extraction step
        and the exit-status contract to have any effect at all.
        """
        assert _extract(tmp_path, "CliCBlockExpectErrorThatCompiles",
                        WORKING_C_BODY, "c-expect-compile-error",
                        language="c", main=C_MAIN).returncode == 0
        checked = _run("check-block", "--force", _the_extracted_block(tmp_path),
                       cwd=tmp_path)
        assert checked.returncode == 1, \
            "checking a C example that declares a compile error it does not " \
            "produce must fail: {}".format(checked.stdout)
        assert "Expected compile error, got none!" in checked.stdout, \
            "the failure must say that the declared compile error never " \
            "arrived: {}".format(checked.stdout)
        assert C_RUN_OUTPUT in _the_run_log(tmp_path), \
            "the example must really have been built and run, or the " \
            "expectation was left unmet by nothing having happened"

    def test_a_c_block_classed_for_ada_fails_and_names_the_class(
            self, tmp_path):
        """check-block on a C example tagged with an Ada run class must fail
        and name the class.

        A run class names a language and buys a block of the other language
        nothing at all.  Seen from where a build sees it, that is the worst
        shape a mistake can take: without this failure the command exits zero
        over an example whose author asked for something that did not happen.

        The example carries a run button as well, so it really is built and
        run and the outcome is fine -- which is what makes the failure
        attributable to the class the author wrote rather than to anything
        that went wrong.  Extraction is asserted to succeed first, so that
        the failure is localized to the check.
        """
        assert _extract(tmp_path, "CliCBlockClassedForAda", WORKING_C_BODY,
                        "ada-run", language="c", main=C_MAIN).returncode == 0, \
            "the extraction step must accept the example, or the failure " \
            "below is not the check's"
        checked = _run("check-block", "--force", _the_extracted_block(tmp_path),
                       cwd=tmp_path)
        assert checked.returncode == 1, \
            "checking an example tagged with the other language's run class " \
            "must fail: {}".format(checked.stdout)
        assert "Wrong language selected for run class 'ada-run'" \
            in checked.stdout, \
            "the failure must name the class the author has to fix: " \
            "{}".format(checked.stdout)
        assert C_RUN_OUTPUT in _the_run_log(tmp_path), \
            "the example must really have been built and run, or the " \
            "failure cannot be attributed to the class"

    def test_an_ada_block_classed_for_c_fails_and_names_the_class(
            self, tmp_path):
        """The mirror, so that the command-level claim is not held by a
        single direction.

        Written out rather than left to the C case above: the two languages'
        class names are separate words in the source, so a command that had
        stopped recognizing one of them would still fail the other test.
        """
        assert _extract(tmp_path, "CliAdaBlockClassedForC", WORKING_ADA_BODY,
                        "c-norun").returncode == 0
        checked = _run("check-block", "--force", _the_extracted_block(tmp_path),
                       cwd=tmp_path)
        assert checked.returncode == 1, \
            "checking an Ada example tagged with a C run class must fail: " \
            "{}".format(checked.stdout)
        assert "Wrong language selected for run class 'c-norun'" \
            in checked.stdout, \
            "the failure must name the class the author has to fix: " \
            "{}".format(checked.stdout)

    def test_a_class_only_edit_is_not_absorbed_by_the_recorded_result(
            self, tmp_path):
        """The whole defect, and the whole fix, through the installed
        command and over a build directory that was not thrown away.

        A course author writes an example, checks it, and it passes.  Later
        they change only its ``:class:`` line -- the source text of the
        example is not touched -- and check again without deleting anything.
        The complete-example hash includes its classes, so extraction selects
        a new directory and removes the old one. The example is now tagged
        with the other language's run class, so it asks for no run and
        therefore for no build, and a run
        reporting success over it would be reporting success over an example
        nothing compiled. The test retains the build directory throughout,
        as the documented local checking loop does, so success cannot depend
        on deleting every earlier result before checking again.

        The example carries no run button, so nothing else can ask for the
        build the class stopped asking for.

        After checking the ordinary edit, place the old successful evidence
        and all its phase logs into the new directory and catalog record,
        giving it the current `accumulated_text_hash_short`. Its input
        fingerprint still describes the old classes. Another
        unforced check must reject that evidence too; a changed public name
        alone must not substitute for validating the saved checking inputs.
        """
        assert _extract(tmp_path, "CliStaleRecord", WORKING_C_BODY,
                        "c-run", language="c", main=C_MAIN,
                        button="no_button").returncode == 0
        first = _run("check-code", "--build-dir", BUILD_DIRECTORY, cwd=tmp_path)
        assert first.returncode == 0, \
            "the example must check out before its class is edited: " \
            "{}".format(first.stdout)

        extracted = _the_extracted_blocks(tmp_path)
        original_result = json.loads(
            extracted[0].with_name(constants.BLOCK_CHECKS_FILENAME).read_text()
        )
        original_logs = {
            check["logfile"]: (extracted[0].parent / check["logfile"]).read_bytes()
            for check in original_result["checks"].values()
            if check["logfile"] is not None
        }
        assert {"build.log", "run.log"}.issubset(original_logs)
        assert _extract(tmp_path, "CliStaleRecord", WORKING_C_BODY,
                        "ada-run", language="c", main=C_MAIN,
                        button="no_button").returncode == 0, \
            "the extraction step must accept the edited example, or the " \
            "failure below is not the check's"
        edited = _the_extracted_blocks(tmp_path)
        assert edited != extracted, \
            "the complete-example reference must change with its classes"
        assert not extracted[0].parent.exists(), \
            "the obsolete example directory must be removed after the edit"

        checked = _run("check-code", "--build-dir", BUILD_DIRECTORY, cwd=tmp_path)
        assert checked.returncode == 1, \
            "an example whose class now names the other language must fail, " \
            "although a successful check of it is on record: {}".format(
                checked.stdout)
        assert "Wrong language selected for run class 'ada-run'" \
            in checked.stdout, \
            "the failure must name the class the author has to fix: " \
            "{}".format(checked.stdout)

        current = json.loads(edited[0].read_text())
        for field in ("text_hash", "text_hash_short", "accumulated_text_hash", "accumulated_text_hash_short"):
            original_result[field] = current[field]
        for name, contents in original_logs.items():
            (edited[0].parent / name).write_bytes(contents)
        replace_saved_result(edited[0], original_result)
        stale = _run("check-code", "--verbose", "--build-dir", BUILD_DIRECTORY,
                     cwd=tmp_path)
        assert stale.returncode == 1, stale.stdout
        assert "Wrong language selected for run class 'ada-run'" in stale.stdout
        assert WARM_CHECK_MESSAGE not in stale.stdout

    def test_an_unchanged_example_keeps_its_recorded_result(self, tmp_path):
        """The control for the test above.

        Reusing the record of an earlier successful check is what the record
        is for, and the report above must not cost every example that has one
        its reuse.  The same example checked twice, with nothing edited in
        between, checks out both times.
        """
        assert _extract(tmp_path, "CliUnchangedRecord", WORKING_C_BODY,
                        "c-run", language="c", main=C_MAIN,
                        button="no_button").returncode == 0
        for attempt in ("first", "second"):
            checked = _run("check-code", "--build-dir", BUILD_DIRECTORY, cwd=tmp_path)
            assert checked.returncode == 0, \
                "the {} check of an unedited example must succeed: " \
                "{}".format(attempt, checked.stdout)

    def test_a_c_block_classed_for_c_succeeds(self, tmp_path):
        """The control for the two above.

        The same C example, tagged with the run class of its own language,
        must go through both commands at status zero -- so the failures above
        are attributable to the class naming the wrong language and not to
        anything about the example, the directive or the fixture.
        """
        assert _extract(tmp_path, "CliCBlockClassedForC", WORKING_C_BODY,
                        "c-run", language="c", main=C_MAIN).returncode == 0
        checked = _run("check-block", "--force", _the_extracted_block(tmp_path),
                       cwd=tmp_path)
        assert checked.returncode == 0, \
            "an example tagged with its own language's run class must " \
            "check out: {}".format(checked.stdout)
        assert C_RUN_OUTPUT in _the_run_log(tmp_path), \
            "the example must really have been built and run"


class TestBlockInfoThatCannotBeRead:
    def test_a_missing_block_info_file_fails_with_a_message(self, tmp_path):
        """A block info file that cannot be loaded counts as a failure, so a
        script gating on the status is not told the example checked out when
        nothing was checked at all.

        The command must say which file it could not read; a crash would also
        end in a failing status and would tell the reader nothing.
        """
        missing = str(tmp_path / "no_such_block.json")
        result = _run("check-block", missing, cwd=tmp_path)

        assert result.returncode == 1, \
            "a block info file that cannot be loaded must count as a failure"
        assert missing in result.stdout, \
            "the message must name the file that could not be read: " \
            "{}".format(result.stdout)
        assert "Traceback" not in result.stderr, \
            "the file must be reported, not crashed on: {}".format(
                result.stderr)

    def test_an_unusable_block_info_file_fails_with_a_message(self, tmp_path):
        """A block info file that is there but cannot be turned into a block
        must be reported the same way a missing one is.

        This is the case a file damaged after it was written falls into --
        truncated, edited, half-copied.  It used to leave the command as a
        traceback: the status was 1 all the same, but only because that is
        what Python gives an uncaught exception, and nothing in the output
        told the reader which file was at fault or why.
        """
        unusable = tmp_path / constants.BLOCK_INFO_FILENAME
        unusable.write_text("{ this is not a block record")

        result = _run("check-block", str(unusable), cwd=tmp_path)

        assert result.returncode == 1, \
            "a block info file that cannot be loaded must count as a failure"
        assert str(unusable) in result.stdout, \
            "the message must name the file that could not be read: " \
            "{}".format(result.stdout)
        assert "Traceback" not in result.stderr, \
            "the file must be reported, not crashed on: {}".format(
                result.stderr)


# ---------------------------------------------------------------------------
# A block the check dropped instead of checking
# ---------------------------------------------------------------------------

class TestABlockTheCheckNeverLookedAt:
    """check-code over a build directory holding a block info file it drops.

    Each of the two ways in prints an ERROR line and moves on to the next
    file, so neither block reaches the check and neither can report an error
    from there.  What is asserted here is the status of the command, because
    that is what a build gates on -- and both of these have printed their
    ERROR line while the command still exited 0, which is a run reporting
    success over an example nothing looked at.

    Both files are made here rather than extracted.  One stands for a record
    damaged after the extraction step wrote it; the other for a record
    written or edited by hand, since the extraction step refuses to write a
    block that names no project.
    """

    def test_an_unreadable_block_info_file_fails_the_run(self, tmp_path):
        """A build directory whose one block info file cannot be read must
        fail the run."""
        block_dir = tmp_path / BUILD_DIRECTORY / "projects" / "Damaged" / "hash1"
        block_dir.mkdir(parents=True)
        unreadable = block_dir / constants.BLOCK_INFO_FILENAME
        unreadable.write_text("{ this is not a block record")

        result = _run("check-code", "--build-dir", BUILD_DIRECTORY, cwd=tmp_path)

        assert result.returncode == 1, \
            "a block info file that could not be read means an example was " \
            "never checked, and the run must say so: {}".format(result.stdout)
        assert str(unreadable) in result.stdout, \
            "the run must name the file it could not read: {}".format(
                result.stdout)
        assert "Traceback" not in result.stderr, \
            "the file must be reported, not crashed on: {}".format(
                result.stderr)

    def test_a_block_naming_no_project_fails_the_run(self, tmp_path):
        """A build directory whose one block info file names no project must
        fail the run, for the same reason: that block was never checked."""
        written = _a_block_record_naming_no_project(
            tmp_path / BUILD_DIRECTORY / "projects" / "NoProject" / "hash1")

        result = _run("check-code", "--build-dir", BUILD_DIRECTORY, cwd=tmp_path)

        assert result.returncode == 1, \
            "a block that names no project is a block that was not checked, " \
            "and the run must say so: {}".format(result.stdout)
        assert written in result.stdout, \
            "the run must name the file whose block it dropped: {}".format(
                result.stdout)

    def test_an_empty_build_directory_still_succeeds(self, tmp_path):
        """A build directory with nothing in it must not fail the run.

        The control for the two tests above: without it they would go on
        passing if check-code had simply started failing for everything.
        """
        (tmp_path / BUILD_DIRECTORY).mkdir()

        result = _run("check-code", "--build-dir", BUILD_DIRECTORY, cwd=tmp_path)

        assert result.returncode == 0, \
            "a build directory holding no blocks has nothing to report: " \
            "{}".format(result.stdout)


@pytest.mark.toolchain
class TestOneBadBlockAmongSeveral:
    """A course whose block info files are not all readable.

    The one property that decides whether reporting an unreadable file
    instead of raising on it was an improvement: the exception it replaced
    left the command while the block info files were still being gathered, so
    not one example in the course was checked, whatever else was wrong with
    it.
    """

    OUTPUTS = ["the first example ran",
               "the second example ran",
               "the third example ran"]

    def test_the_other_examples_are_still_checked(self, tmp_path):
        """One unreadable block info file must fail the run and must not cost
        the other examples in the course their check.

        The run logs are what shows they were checked: an example's output
        can only reach one by being extracted, built and executed.
        """
        rst_file = _write_course_of_several_blocks(
            tmp_path, "CliCourseMixed", self.OUTPUTS)
        extracted = _run("extract-code", "--build-dir", BUILD_DIRECTORY, rst_file,
                         cwd=tmp_path)
        assert extracted.returncode == 0, \
            "the course must extract cleanly, or the check that follows is " \
            "not failing on the damaged file: {}".format(extracted.stdout)

        written = _the_extracted_blocks(tmp_path)
        assert len(written) == len(self.OUTPUTS), \
            "expected one block info file per example, got {}".format(
                [str(path) for path in written])

        damaged = written[0]
        damaged_output = [output for output in self.OUTPUTS
                          if output in damaged.read_text()]
        assert len(damaged_output) == 1, \
            "the file about to be damaged must belong to exactly one of the " \
            "examples, got {}".format(damaged_output)
        damaged.write_text("{ this is not a block record")

        checked = _run("check-code", "--build-dir", BUILD_DIRECTORY, cwd=tmp_path)

        assert checked.returncode == 1, \
            "the damaged file means an example was never checked, and the " \
            "run must say so: {}".format(checked.stdout)

        ran = "\n".join(path.read_text()
                        for path in (tmp_path / BUILD_DIRECTORY).rglob("run.log"))

        for output in self.OUTPUTS:
            if output == damaged_output[0]:
                assert output not in ran, \
                    "the example whose block info file was damaged cannot " \
                    "have been run: {}".format(ran)
            else:
                assert output in ran, \
                    "an example whose block info file was untouched must " \
                    "still have been checked and run: {} is missing from " \
                    "{}".format(output, ran)


# ---------------------------------------------------------------------------
# A course the extraction step refuses
# ---------------------------------------------------------------------------

class TestACourseWhoseBlockNamesNoProject:
    def test_nothing_is_extracted_and_the_run_fails(self, tmp_path):
        """A course with a code block that names no project must fail the
        extraction, and must leave no block info file behind.

        That is what makes the check's "block has no project" arm reachable
        only from a file written or edited by hand: the extraction step stops
        the whole run on such a block before it writes anything, so no file
        it produced can carry one.  The good block is written first so that a
        step which wrote as it went would be caught leaving the first one on
        disk.
        """
        indented = "\n".join("   " + line
                             for line in WORKING_ADA_BODY.splitlines())
        (tmp_path / "course.rst").write_text(
            ".. code:: ada project=CliCourseNamed main=main.adb run_button\n"
            "\n"
            "{}\n"
            "\n"
            "Explanatory paragraph.\n"
            "\n"
            ".. code:: ada main=main.adb run_button\n"
            "\n"
            "{}\n"
            "\n"
            "Another paragraph.\n".format(indented, indented))

        result = _run("extract-code", "--build-dir", BUILD_DIRECTORY, "course.rst",
                      cwd=tmp_path)

        assert result.returncode == 1, \
            "a code block with no project name must fail the extraction: " \
            "{}".format(result.stdout)
        assert _block_info_files_written(tmp_path) == [], \
            "the extraction step must write no block info file at all when " \
            "it refuses a course: {}".format(
                [str(path) for path in _block_info_files_written(tmp_path)])


# ---------------------------------------------------------------------------
# A course whose block record was damaged between runs
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestACourseWhoseBlockRecordWasDamaged:
    """extract-code finding a record it wrote earlier and cannot read now.

    A build directory is reused between runs, so a record damaged by an
    interrupted run survives into the next one.  Extraction rewrites it and
    carries on, which is the right outcome and used to be a traceback -- and
    because the outcome is a success, the message is the only thing that says
    the file was ever damaged.

    Asserted through the commands rather than in process, because what makes
    the repair honest is the pair of statuses: the extraction succeeds, and
    the example it repaired is then really checked.
    """

    DAMAGED_RECORD = "{ this is not a block record"

    def test_the_record_is_rebuilt_and_the_example_is_still_checked(
            self, tmp_path):
        """A damaged block record must be rebuilt with a warning naming it,
        the extraction must still succeed, and the example must still be
        checked afterwards.

        The last clause is not something the warning claims -- it says only
        that the example is still extracted and the run was not cut short --
        which is exactly why it is the one most likely to rot: a repair that
        printed the line and left the record unusable would satisfy the
        status and the message and still leave the example unchecked.  The
        run log is what settles it -- the output below can only get there by
        the example being built and executed.
        """
        assert _extract(tmp_path, "CliCourseRebuilt",
                        WORKING_ADA_BODY).returncode == 0, \
            "the course must extract cleanly first, or there is no record to " \
            "damage"

        written = _the_extracted_blocks(tmp_path)
        assert len(written) == 1, \
            "expected one block record after the first extraction, got " \
            "{}".format([str(path) for path in written])
        record = written[0]
        record.write_text(self.DAMAGED_RECORD)

        again = _run("extract-code", "--build-dir", BUILD_DIRECTORY, "course.rst",
                     cwd=tmp_path)

        assert again.returncode == 0, \
            "rebuilding a damaged record is a recovery, so the extraction " \
            "must still succeed: {}".format(again.stdout)
        assert "WARNING" in again.stdout, \
            "a rebuilt record must be announced as a warning: {}".format(
                again.stdout)
        # The repair runs from inside the project directory, so the record is
        # named relative to it.  Derived from the real path rather than
        # written out here.
        named_as = "{}/{}".format(record.parent.name, record.name)
        assert named_as in again.stdout, \
            "the warning must name the record it rebuilt: {}".format(
                again.stdout)
        assert "course.rst" in again.stdout, \
            "the warning must say which block it is about, or the record it " \
            "names cannot be located from the message alone: {}".format(
                again.stdout)
        assert "extracted and the run was not cut short" in again.stdout, \
            "the warning must say the run was not cut short: {}".format(
                again.stdout)
        assert "Traceback" not in again.stderr, \
            "the record must be rebuilt, not crashed on: {}".format(
                again.stderr)

        assert record.read_text() != self.DAMAGED_RECORD, \
            "the damaged record must have been rewritten, not merely reported"

        checked = _run("check-code", "--build-dir", BUILD_DIRECTORY, cwd=tmp_path)
        assert checked.returncode == 0, \
            "the example whose record was rebuilt must still check out: " \
            "{}".format(checked.stdout)
        assert RUN_OUTPUT in _the_run_log(tmp_path), \
            "the example must really have been built and run after its " \
            "record was rebuilt"


# ---------------------------------------------------------------------------
# A build directory in which the record's name is held by a directory
# ---------------------------------------------------------------------------


@pytest.mark.toolchain
class TestACourseWhoseBlockRecordIsADirectory:
    """extract-code finding a directory where a record it wrote earlier stood.

    An interrupted copy into a kept build directory leaves this behind.  It is
    not a damaged record -- it is no record at all, because nothing can open
    it -- and the two cases end differently: a block directory with no record
    is removed and extracted again, while a record reported as rebuilt is one
    that was read and found unusable.

    Asserted through the command because the cost of getting it wrong is paid
    there: the run reports a repair it did not make and then ends in a
    traceback, which is what a build driving these commands sees.
    """

    def test_the_block_directory_is_extracted_again_without_a_traceback(
            self, tmp_path):
        """A record name held by a directory must leave the run succeeding,
        with the record a readable file again and no rebuild announced."""
        assert _extract(tmp_path, "CliCourseRecordIsADirectory",
                        WORKING_ADA_BODY).returncode == 0, \
            "the course must extract cleanly first, or there is no record " \
            "for a directory to stand in place of"

        record = pathlib.Path(_the_extracted_block(tmp_path))
        record.unlink()
        record.mkdir()

        again = _run("extract-code", "--build-dir", BUILD_DIRECTORY, "course.rst",
                     cwd=tmp_path)

        assert "Traceback" not in again.stderr, \
            "a record name held by a directory must be extracted again, not " \
            "crashed on: {}".format(again.stderr)
        assert again.returncode == 0, \
            "extracting the block again is a recovery, so the run must still " \
            "succeed: {}".format(again.stdout)
        assert "no JSON info file" in again.stdout, \
            "nothing could be read, so the run must report a block directory " \
            "with no record rather than a record it rebuilt: {}".format(
                again.stdout)
        assert "being rebuilt" not in again.stdout, \
            "no record was read, so none may be announced as rebuilt: " \
            "{}".format(again.stdout)

        assert record.is_file(), \
            "the block directory was extracted again, so its record must be " \
            "a file once more"
        assert blocks.CodeBlock.from_json_file(str(record)) is not None, \
            "the record written in place of the directory must read back as " \
            "a block: {}".format(record.read_text())

        checked = _run("check-code", "--build-dir", BUILD_DIRECTORY, cwd=tmp_path)
        assert checked.returncode == 0, \
            "the example extracted again must check out: {}".format(
                checked.stdout)
        assert RUN_OUTPUT in _the_run_log(tmp_path), \
            "the example must really have been built and run after its block " \
            "directory was extracted again"


# ---------------------------------------------------------------------------
# Command lines that are rejected before any example is looked at
# ---------------------------------------------------------------------------

class TestRejectedCommandLines:
    def test_check_code_needs_somewhere_to_look(self, tmp_path):
        """check-code with neither a build directory nor a project list has
        nothing to check and must fail rather than report success over
        nothing."""
        result = _run("check-code", cwd=tmp_path)
        assert result.returncode == 1, \
            "check-code must fail when it is told nowhere to look: " \
            "{}".format(result.stdout)

    def test_extract_code_needs_somewhere_to_write(self, tmp_path):
        """extract-code with neither a build directory nor a project list has
        nowhere to put what it extracts and must fail."""
        rst_file = _write_course(tmp_path, "CliNoDestination", WORKING_ADA_BODY)
        result = _run("extract-code", rst_file, cwd=tmp_path)
        assert result.returncode == 1, \
            "extract-code must fail when it is told nowhere to write: " \
            "{}".format(result.stdout)

    @pytest.mark.parametrize("command",
                             ["extract-code", "check-code", "check-block"])
    def test_an_unknown_switch_is_rejected_outright(self, command, tmp_path):
        """A command line that cannot be parsed is rejected with a status of
        its own, so that a script can tell a mistyped invocation apart from an
        example that failed its check."""
        result = _run(command, "--no-such-switch", cwd=tmp_path)
        assert result.returncode == 2, \
            "{} must reject an unknown switch with the argument-parsing " \
            "status: {}".format(command, result.stderr)


# ---------------------------------------------------------------------------
# Reusing checks across command invocations
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestRetainedCheckCache:
    @staticmethod
    def _syntax_example(directory, body=WORKING_ADA_BODY):
        extracted = _extract(
            directory,
            "CachedSyntax",
            body,
            classes="ada-syntax-only",
            button="no_button",
        )

        assert extracted.returncode == 0, extracted.stdout + extracted.stderr

        block_record = pathlib.Path(_the_extracted_block(directory))
        check_record = block_record.parent / constants.BLOCK_CHECKS_FILENAME
        return block_record, check_record

    def test_unchanged_check_reuses_result_but_force_rechecks(self, tmp_path):
        _, record = self._syntax_example(tmp_path)

        first = _run("check-code", "--build-dir", BUILD_DIRECTORY, cwd=tmp_path)

        assert first.returncode == 0, first.stdout + first.stderr

        before = record.read_bytes()

        second = _run("check-code", "--build-dir", BUILD_DIRECTORY, "--verbose", cwd=tmp_path)

        assert second.returncode == 0, second.stdout + second.stderr
        assert WARM_CHECK_MESSAGE in second.stdout
        assert record.read_bytes() == before

        forced = _run(
            "check-code", "--build-dir", BUILD_DIRECTORY, "--force", "--verbose", cwd=tmp_path
        )

        assert forced.returncode == 0, forced.stdout + forced.stderr
        assert WARM_CHECK_MESSAGE not in forced.stdout
        assert record.read_bytes() != before
        assert json.loads(record.read_text())["checks"]["SYNTAX"]["status_ok"] is True

    def test_changed_source_cannot_reuse_success(self, tmp_path):
        block_record, record = self._syntax_example(tmp_path)

        first = _run("check-code", "--build-dir", BUILD_DIRECTORY, cwd=tmp_path)

        assert first.returncode == 0, first.stdout + first.stderr

        old_fingerprint = json.loads(record.read_text())["fingerprint"]
        (block_record.parent / "main.adb").write_text("this is invalid Ada;\n")

        second = _run("check-block", str(block_record), "--verbose", cwd=tmp_path)

        assert second.returncode == 1, second.stdout + second.stderr
        assert WARM_CHECK_MESSAGE not in second.stdout

        after = json.loads(record.read_text())

        assert after["status_ok"] is False
        assert after["checks"]["SYNTAX"]["status_ok"] is False
        assert after["fingerprint"] != old_fingerprint

    def test_tighter_column_limit_cannot_reuse_success(self, tmp_path):
        body = COLUMN_LIMIT_ADA_BODY
        _, record = self._syntax_example(tmp_path, body)

        wide = _run(
            "check-code", "--build-dir", BUILD_DIRECTORY, "--max-columns", "80", cwd=tmp_path
        )

        assert wide.returncode == 0, wide.stdout + wide.stderr

        before = json.loads(record.read_text())["fingerprint"]

        narrow = _run(
            "check-code",
            "--build-dir",
            BUILD_DIRECTORY,
            "--max-columns",
            "50",
            "--verbose",
            cwd=tmp_path,
        )

        assert narrow.returncode == 1, narrow.stdout + narrow.stderr
        assert WARM_CHECK_MESSAGE not in narrow.stdout

        after = json.loads(record.read_text())

        assert after["status_ok"] is False
        assert after["fingerprint"] != before

    def test_tool_version_is_queried_before_reusing_an_existing_result(self, tmp_path):
        _, record = self._syntax_example(tmp_path)
        toolchain_info.init_toolchain_info()
        compiler = (
            pathlib.Path(toolchain_info.TOOLCHAIN_PATH["root"])
            / "gnat"
            / toolchain_info.DEFAULT_VERSION["gnat"]
            / "bin"
            / "gcc"
        )

        assert compiler.is_file()

        version_file = tmp_path / "compiler-version"
        calls_file = tmp_path / "compiler-calls"
        version_file.write_text("test compiler version one\n")

        proxy = tmp_path / "gcc"
        shutil.copyfile(PROCESS_SUPPORT / "compiler_proxy.py", proxy)
        proxy.chmod(0o755)
        environment = configured_tool_environment(tmp_path, {"gcc": proxy})
        environment.update(
            PIPELINE_TEST_REAL_COMPILER=str(compiler),
            PIPELINE_TEST_COMPILER_VERSION_FILE=str(version_file),
            PIPELINE_TEST_COMPILER_CALLS_FILE=str(calls_file),
        )

        first = _run(
            "check-code", "--build-dir", BUILD_DIRECTORY, cwd=tmp_path, env=environment
        )

        assert first.returncode == 0, first.stdout + first.stderr

        before = json.loads(record.read_text())["fingerprint"]

        assert calls_file.read_text().splitlines() == ["compile"]

        version_file.write_text("test compiler version two\n")

        second = _run(
            "check-code",
            "--build-dir",
            BUILD_DIRECTORY,
            "--verbose",
            cwd=tmp_path,
            env=environment,
        )

        assert second.returncode == 0, second.stdout + second.stderr
        assert WARM_CHECK_MESSAGE not in second.stdout
        assert calls_file.read_text().splitlines() == ["compile", "compile"]
        assert json.loads(record.read_text())["fingerprint"] != before

    # -----------------------------------------------------------------------
    # Required phase evidence and log files
    # -----------------------------------------------------------------------

    @pytest.mark.parametrize("damage", ["phase", "log", "phase_and_inventory"])
    @pytest.mark.parametrize("storage", ["canonical", "legacy"])
    def test_missing_run_evidence_rechecks_completed_runnable_example(
        self, tmp_path, damage, storage
    ):
        extracted = _extract(tmp_path, "CachedRun", WORKING_ADA_BODY)

        assert extracted.returncode == 0, extracted.stdout + extracted.stderr

        block_record = pathlib.Path(_the_extracted_block(tmp_path))
        record = block_record.parent / constants.BLOCK_CHECKS_FILENAME

        first = _run("check-block", str(block_record), cwd=tmp_path)

        assert first.returncode == 0, first.stdout + first.stderr

        data = json.loads(record.read_text())

        assert "RUN" in data["checks"]
        assert "RUN" in data["completed_checks"]

        if storage == "legacy":
            legacy_store(inventory.Inventory(tmp_path / BUILD_DIRECTORY))

        if damage == "phase":
            del data["checks"]["RUN"]
            record.write_text(json.dumps(data))
        elif damage == "log":
            (block_record.parent / data["checks"]["RUN"]["logfile"]).unlink()
        else:
            saved = checks.BlockCheck.from_json_file(str(record))
            assert saved is not None
            del saved.checks["RUN"]
            saved.to_json_file(str(record))
            (block_record.parent / "run.log").unlink()

        if storage == "canonical" and damage != "log":
            replace_saved_result(block_record, json.loads(record.read_text()))

        second = _run("check-block", str(block_record), "--verbose", cwd=tmp_path)

        assert second.returncode == 0, second.stdout + second.stderr
        assert WARM_CHECK_MESSAGE not in second.stdout
        assert json.loads(record.read_text())["checks"]["RUN"]["status_ok"] is True
        assert RUN_OUTPUT in (block_record.parent / "run.log").read_text()

    @pytest.mark.parametrize("phase", ["BUILD", "RUN", "PROVE"])
    @pytest.mark.parametrize("storage", ["canonical", "legacy"])
    def test_public_writer_cannot_hide_missing_tool_log_by_removing_reference(
        self, tmp_path, phase, storage
    ):
        if phase == "PROVE":
            body = "procedure Main with SPARK_Mode is\nbegin\n   null;\nend Main;"
            button = "prove_button"
        else:
            body = WORKING_ADA_BODY
            button = "run_button"

        extracted = _extract(tmp_path, "MissingLogReference", body, button=button)

        assert extracted.returncode == 0, extracted.stdout + extracted.stderr

        block_record = pathlib.Path(_the_extracted_block(tmp_path))
        record = block_record.parent / constants.BLOCK_CHECKS_FILENAME

        first = _run("check-block", str(block_record), cwd=tmp_path)

        assert first.returncode == 0, first.stdout + first.stderr

        saved = checks.BlockCheck.from_json_file(str(record))

        assert saved is not None

        previous = saved.checks[phase]

        assert previous.status_ok is True and previous.logfile is not None

        if storage == "legacy":
            legacy_store(inventory.Inventory(tmp_path / BUILD_DIRECTORY))

        (block_record.parent / previous.logfile).unlink()
        timestamp = previous.timestamp
        previous.logfile = None
        saved.to_json_file(str(record))

        if storage == "canonical":
            replace_saved_result(block_record, json.loads(record.read_text()))

        second = _run("check-block", str(block_record), "--verbose", cwd=tmp_path)

        assert second.returncode == 0, second.stdout + second.stderr
        assert WARM_CHECK_MESSAGE not in second.stdout

        restored = checks.BlockCheck.from_json_file(str(record))

        assert restored is not None

        phase_result = restored.checks[phase]

        assert phase_result.status_ok is True
        assert phase_result.timestamp > timestamp
        assert phase_result.logfile is not None
        assert (block_record.parent / phase_result.logfile).is_file()

    # -----------------------------------------------------------------------
    # Expected compiler failures and raw outcomes
    # -----------------------------------------------------------------------

    @pytest.mark.parametrize(
        "language,body,main,expected_class",
        [
            ("ada", BROKEN_ADA_BODY, "main.adb", "ada-expect-compile-error"),
            (
                "c",
                "!main.c\nint Missing_Name(void);\n"
                "int main(void) { return Missing_Name(); }",
                "main.c",
                "c-expect-compile-error",
            ),
        ],
    )
    def test_expected_compile_error_without_run_detail_is_reusable(
        self, tmp_path, language, body, main, expected_class
    ):
        extracted = _extract(
            tmp_path,
            "ExpectedFailure",
            body,
            classes=expected_class,
            language=language,
            main=main,
            button="run_button",
        )

        assert extracted.returncode == 0, extracted.stdout + extracted.stderr

        block_record = pathlib.Path(_the_extracted_block(tmp_path))
        record = block_record.parent / constants.BLOCK_CHECKS_FILENAME

        first = _run("check-code", "--build-dir", BUILD_DIRECTORY, cwd=tmp_path)

        assert first.returncode == 0, first.stdout + first.stderr

        before = record.read_bytes()
        data = json.loads(before)

        assert json.loads(block_record.read_text())["run_it"] is True
        assert data["checks"]["BUILD"]["status_ok"] is True
        assert type(data["checks"]["BUILD"]["returncode"]) is int
        assert data["checks"]["BUILD"]["returncode"] != 0
        assert data["status_ok"] is True
        assert "RUN" not in data["checks"]

        second = _run("check-code", "--build-dir", BUILD_DIRECTORY, "--verbose", cwd=tmp_path)

        assert second.returncode == 0, second.stdout + second.stderr
        assert WARM_CHECK_MESSAGE in second.stdout
        assert record.read_bytes() == before

    @pytest.mark.parametrize("failed_phase", ["SYNTAX", "BUILD"])
    def test_genuine_prior_failure_without_run_is_reused(self, tmp_path, failed_phase):
        if failed_phase == "SYNTAX":
            body = COLUMN_LIMIT_ADA_BODY
        else:
            body = BROKEN_ADA_BODY

        extracted = _extract(tmp_path, "PriorFailure", body, button="run_button")

        assert extracted.returncode == 0, extracted.stdout + extracted.stderr

        block_record = pathlib.Path(_the_extracted_block(tmp_path))
        record = block_record.parent / constants.BLOCK_CHECKS_FILENAME

        first = _run(
            "check-code", "--build-dir", BUILD_DIRECTORY, "--max-columns", "50", cwd=tmp_path
        )

        assert first.returncode == 1, first.stdout + first.stderr

        before = record.read_bytes()
        data = json.loads(before)

        assert data["status_ok"] is False
        assert data["checks"][failed_phase]["status_ok"] is False

        if failed_phase == "BUILD":
            assert data["checks"]["BUILD"]["returncode"] != 0
        else:
            assert data["checks"]["BUILD"]["returncode"] == 0

        assert "RUN" not in data["checks"]

        second = _run(
            "check-code",
            "--build-dir",
            BUILD_DIRECTORY,
            "--max-columns",
            "50",
            "--verbose",
            cwd=tmp_path,
        )

        assert second.returncode == 1, second.stdout + second.stderr
        assert WARM_CHECK_MESSAGE in second.stdout
        assert record.read_bytes() == before

    @pytest.mark.parametrize(
        "language,body,main,expected_class,output",
        [
            (
                "ada",
                WORKING_ADA_BODY,
                "main.adb",
                "ada-expect-compile-error",
                RUN_OUTPUT,
            ),
            ("c", WORKING_C_BODY, C_MAIN, "c-expect-compile-error", C_RUN_OUTPUT),
        ],
    )
    @pytest.mark.parametrize("storage", ["canonical", "legacy"])
    def test_unmet_compile_error_expectation_still_requires_completed_run_evidence(
        self, tmp_path, language, body, main, expected_class, output, storage
    ):
        extracted = _extract(
            tmp_path,
            "UnexpectedBuildSuccess",
            body,
            classes=expected_class,
            language=language,
            main=main,
            button="run_button",
        )

        assert extracted.returncode == 0, extracted.stdout + extracted.stderr

        block_record = pathlib.Path(_the_extracted_block(tmp_path))
        record = block_record.parent / constants.BLOCK_CHECKS_FILENAME

        first = _run("check-block", str(block_record), cwd=tmp_path)

        assert first.returncode == 1, first.stdout + first.stderr

        saved = checks.BlockCheck.from_json_file(str(record))

        assert saved is not None
        assert saved.status_ok is False
        assert saved.checks["BUILD"].returncode == 0
        assert saved.checks["BUILD"].status_ok is True
        assert saved.checks["RUN"].status_ok is True
        assert saved.checks["BUTTONS"].status_ok is False
        assert output in (block_record.parent / "run.log").read_text()

        complete = record.read_bytes()

        warm = _run("check-block", str(block_record), "--verbose", cwd=tmp_path)

        assert warm.returncode == 1, warm.stdout + warm.stderr
        assert WARM_CHECK_MESSAGE in warm.stdout
        assert record.read_bytes() == complete

        if storage == "legacy":
            legacy_store(inventory.Inventory(tmp_path / BUILD_DIRECTORY))

        del saved.checks["RUN"]
        saved.to_json_file(str(record))
        if storage == "canonical":
            replace_saved_result(block_record, json.loads(record.read_text()))

        (block_record.parent / "run.log").unlink()
        damaged = record.read_bytes()

        repaired = _run("check-block", str(block_record), "--verbose", cwd=tmp_path)

        assert repaired.returncode == 1, repaired.stdout + repaired.stderr
        assert WARM_CHECK_MESSAGE not in repaired.stdout
        assert record.read_bytes() != damaged

        restored = checks.BlockCheck.from_json_file(str(record))

        assert restored is not None and restored.status_ok is False
        assert restored.checks["BUILD"].returncode == 0
        assert restored.checks["RUN"].status_ok is True
        assert output in (block_record.parent / "run.log").read_text()

    def test_legacy_build_without_raw_outcome_is_rechecked(self, tmp_path):
        extracted = _extract(tmp_path, "LegacyBuildOutcome", WORKING_ADA_BODY)

        assert extracted.returncode == 0, extracted.stdout + extracted.stderr

        block_record = pathlib.Path(_the_extracted_block(tmp_path))
        record = block_record.parent / constants.BLOCK_CHECKS_FILENAME

        first = _run("check-block", str(block_record), cwd=tmp_path)

        assert first.returncode == 0, first.stdout + first.stderr

        data = json.loads(record.read_text())
        old_run_time = data["checks"]["RUN"]["timestamp"]
        legacy_store(inventory.Inventory(tmp_path / BUILD_DIRECTORY))

        del data["checks"]["BUILD"]["returncode"]
        record.write_text(json.dumps(data))

        second = _run("check-block", str(block_record), "--verbose", cwd=tmp_path)

        assert second.returncode == 0, second.stdout + second.stderr
        assert WARM_CHECK_MESSAGE not in second.stdout

        restored = json.loads(record.read_text())

        assert restored["checks"]["BUILD"]["returncode"] == 0
        assert restored["checks"]["RUN"]["timestamp"] > old_run_time
