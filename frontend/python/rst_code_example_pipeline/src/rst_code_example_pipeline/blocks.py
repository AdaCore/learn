from __future__ import annotations

import os
import re
import hashlib
import json
from typing import Any, TypedDict

from . import colors as C
from . import constants
from . import toolchain_info

class AccumulationFailure(TypedDict):
    """Record where and why an earlier block failed during extraction."""

    line: int
    text_hash: str | None
    message: str


class Block(object):
    @staticmethod
    def get_blocks_from_rst(rst_file: str, input_text: str) -> list[Block]:
        lang_re = re.compile(r"\s*.. code::\s*(\w+)?\s*")
        project_re = re.compile(r"\s*.. code::.*project=(\S+)?")
        main_re = re.compile(r"\s*.. code::.*main=(\S+)?")
        manual_chop_re = re.compile(r"\s*.. code::.*manual_chop?")
        button_re = re.compile(r"\s+(\S+)_button")
        code_config_re = re.compile(r":code-config:`(.*)?`")
        classes_re = re.compile(r"\s*:class:\s*(.+)")
        switches_re = re.compile(r"\s*.. code::.*switches=(\S+)?")
        compiler_switches_re = re.compile(r"Compiler[(](\S+)?[)]")
        gnat_version_re=re.compile(r"\s*.. code::.*gnat=(\S+)?")
        gnatprove_version_re=re.compile(r"\s*.. code::.*gnatprove=(\S+)?")
        gprbuild_version_re=re.compile(r"\s*.. code::.*gprbuild=(\S+)?")

        blocks: list[Block] = []
        lines = input_text.splitlines()

        def first_nonws(line):
            for i, c in enumerate(line):
                if not c.isspace():
                    return i
            return 0

        indents = map(first_nonws, lines)

        classes: list[str] = []
        compiler_switches: list[str] = []
        buttons: list[str] = []
        cb_start = -1
        cb_indent = -1
        lang = ""
        project: str | None = None
        main_file: str | None = None
        manual_chop: bool | None = None
        gnat_version: list[str] | None = None
        gnatprove_version: list[str] | None = None
        gprbuild_version: list[str] | None = None
        last_line_number = -1

        def is_empty(line):
            return (not line) or line.isspace()

        def reset_block_info():
            # Reset information for next block
            nonlocal classes, cb_start, cb_indent, lang

            classes, cb_start, cb_indent, lang = [], -1, -1, ""

        def process_block(i, line, indent):
            nonlocal classes, cb_start, cb_indent, lang

            if cb_indent == -1 and not is_empty(line):
                cb_indent = indent

            if indent < cb_indent and not is_empty(line):
                text = ("\n".join(l[cb_indent:] for l in lines[cb_start:i]))
                text = text[1:]     # Remove first newline

                assert gnat_version is not None
                assert gnatprove_version is not None
                assert gprbuild_version is not None
                blocks.append(CodeBlock(
                    rst_file,
                    cb_start,
                    i,
                    text,
                    lang,
                    project,
                    main_file,
                    gnat_version,
                    gnatprove_version,
                    gprbuild_version,
                    compiler_switches,
                    classes,
                    manual_chop,
                    buttons
                ))

                reset_block_info()

            m = classes_re.match(line)

            if m:
                classes = [str.strip(l) for l in m.groups()[0].split(",")]
                cb_start = i + 1

        def start_code_block(i, line, indent):
            nonlocal cb_start, lang, project, main_file, manual_chop, \
                     buttons, compiler_switches, \
                     gnat_version, gnatprove_version, gprbuild_version

            lang_match = lang_re.match(line)
            assert lang_match is not None
            cb_start, lang = (i + 1, lang_match.groups()[0])
            project_match = project_re.match(line)
            project = project_match.groups()[0] if project_match is not None else None

            main_file_match = main_re.match(line)
            # Retrieve actual main filename
            main_file = main_file_match.groups()[0] if main_file_match is not None else None
            if lang == "c":
                manual_chop = True
            else:
                manual_chop = (manual_chop_re.match(line) is not None)
            buttons = button_re.findall(line)

            project_gnat_version = gnat_version_re.match(line)
            project_gnatprove_version = gnatprove_version_re.match(line)
            project_gprbuild_version = gprbuild_version_re.match(line)

            if project_gnat_version is not None:
                gnat_version = ["selected", project_gnat_version.groups()[0]]
            else:
                gnat_version = ["default", toolchain_info.get_toolchain_default_version('gnat')]
            if project_gnatprove_version is not None:
                gnatprove_version = ["selected", project_gnatprove_version.groups()[0]]
            else:
                gnatprove_version = ["default", toolchain_info.get_toolchain_default_version('gnatprove')]
            if project_gprbuild_version is not None:
                gprbuild_version = ["selected", project_gprbuild_version.groups()[0]]
            else:
                gprbuild_version = ["default", toolchain_info.get_toolchain_default_version('gprbuild')]

            all_switches = switches_re.match(line)

            compiler_switches = []
            if all_switches is not None:
                all_switches_str = all_switches.groups()[0]
                compiler_switches_match = compiler_switches_re.match(all_switches_str)
                if compiler_switches_match is not None:
                    compiler_switches = [str.strip(l)
                        for l in compiler_switches_match.groups()[0].split(",")]

            # Add default switches
            default_switches = {
                "Builder": [],
                "Compiler": [
                    "-gnata",
                ],
            }

            for category in default_switches:
                for sw in default_switches[category]:
                    if sw not in compiler_switches:
                        compiler_switches.append(sw)


        def start_config_block(i, line, indent):
            blocks.append(ConfigBlock(
                rst_file,
                **dict(
                    kv.split('=')
                    for kv in code_config_re.findall(line)[0].split(";"))
            ))


        reset_block_info()

        for i, (line, indent) in enumerate(zip(lines, indents)):
            last_line_number = i

            if cb_start != -1:
                process_block(i, line, indent)
            # Not `else`: the line that ends a block (the first one indented
            # less than its body) may itself start the next one.  A
            # ``.. code::`` directly following a code block, with no prose
            # between them, was otherwise consumed as the terminator and
            # never seen as a directive, so the second block vanished.
            if cb_start == -1:
                if line[indent:].startswith(".. code::"):
                    start_code_block(i, line, indent)
                elif line[indent:].startswith(":code-config:"):
                    start_config_block(i, line, indent)

        if cb_start != -1:
            print("{}: code block (start: {}, project: {}) doesn't have explanatory section!".format(
                    C.col("WARNING", C.Colors.YELLOW), cb_start, project))
            process_block(last_line_number + 1, "END", 0)

            # Error: unable to process last code block
            if cb_start != -1:
                print("{}: code block (start: {}, project: {}) hasn't been successfully processed!".format(
                    C.col("ERROR", C.Colors.RED), cb_start, project))
                exit(1)

        return blocks

    def to_json_file(self, json_filename: str | None = None) -> None:
        """Write block fields as JSON to json_filename, or block_info.json.

        Opening and serialization errors propagate to the caller.
        """
        block_info = vars(self)

        if json_filename is None:
            json_filename = constants.BLOCK_INFO_FILENAME
        with open(json_filename, u'w') as f:
            json.dump(block_info, f, indent=4)

class CodeBlock(Block):
    """Describe one parsed code example and its extracted files.

    The [extract_projects.analyze_file() function](extract_projects.py) fills
    the source and project filenames. The [check_code_block.check_block()
    function](check_code_block.py) reads the requested operations and
    expectations.

    text_hash and text_hash_short describe this block's own text throughout
    extraction. When omitted, the constructor computes the hexadecimal
    [SHA-512 and MD5 digests](https://docs.python.org/3/library/hashlib.html#hash-algorithms)
    of str(text).encode("utf-8"), respectively. The MD5 contains all 32 hexadecimal
    characters despite the field's name. Supplied digests are retained.

    The accumulated digests describe the complete example, including earlier
    source contributions. On a newly parsed block, they remain None until
    extraction prepares its files and configuration. [example_bytes()](identities.py) defines the canonical
    input used for both digests. A renderer reads the saved accumulated MD5
    reference, which names the downloadable example directory; the displayed
    block alone does not supply its dependencies.

    Attributes:
        accumulated_text_hash (str, optional): Hexadecimal SHA-512 digest of
            the complete named files, generated configuration, and requested
            settings. Extraction computes it from the same bytes as the
            accumulated MD5. None means no complete-example digest was supplied
            or calculated; the constructor does not derive it from block text.

        accumulated_text_hash_short (str, optional): Full hexadecimal MD5 of
            those complete inputs, used as the public reference within a
            project. It remains None until supplied or calculated by extraction.
            text_hash_short continues to describe only this block's text.

        effective_sources (dict[str, str], optional): Names of all source files
            accumulated through this block, mapped to digests of their byte
            contents. Extraction records this using
            [identities.source_snapshot()](identities.py). In contrast,
            source_files lists only the files introduced by this block.

        extraction (dict, optional): Input information recorded by
            [SourceCache.prepare()](extraction_cache.py) and saved during
            extraction. It contains a key and inputs mapping when those inputs
            could be identified; None means that information is unavailable.
            This field is excluded from the checking-input fingerprint. A known
            key does not guarantee that a cache record was written.

    The optional source and extraction fields default to None. For result reuse,
    [cache.input_fingerprint()](cache.py) describes the checking inputs and
    [cache.can_reuse()](cache.py) compares that identity and validates saved
    phase records. The public MD5 is a reader's reference within a project;
    checking reuse still requires the independently validated inputs and results.
    """

    @staticmethod
    def from_json_file(json_filename: str | None = None) -> CodeBlock | None:
        """Reads a code block back from the block info file written for it

        Args:
            json_filename (str, optional): The file to read. Defaults to
                ``block_info.json`` in the current working directory, which
                is the name the extraction step writes and the place the
                checking step changes into.

        Returns:
            CodeBlock, optional: The code block the file describes, or None
            when it does not describe one.

        Note:
            **A file that cannot be turned into a code block yields None
            rather than an exception**, and that is the part callers build
            on. Nothing on this side decides what an unreadable code block
            means for a run -- the callers do, and they differ: the
            checking commands leave the code block unchecked and fail the
            run over it, while extraction warns and rewrites the record
            from the ReST source. What is decided here is that the *reason*
            is reported before it is lost, since only this side has it.

            Two files reduce to None without a word: one that is not there,
            and one whose name is not a regular file at all. Neither is a
            complaint worth making -- the first is the ordinary way to ask
            whether a code block has been extracted yet.

            The reasons that *are* reported are a file that does not decode
            as UTF-8, one that does not parse as JSON, and one that parses
            into something that is not a code block record. **That list is
            not exhaustive, and it is a list of exception types rather than
            of intent**: it names the ways a file has actually been seen to
            be unusable, so a file unusable in some other way still raises
            out of here. Reading a deeply enough nested JSON array is the
            known example, and opening the file is outside the guard
            entirely, so a file whose permissions forbid reading raises as
            well.
        """

        if json_filename is None:
            json_filename = constants.BLOCK_INFO_FILENAME

        if os.path.isfile(json_filename):
            with open(json_filename, u'r') as f:
                try:
                    block_info_json = json.load(f)
                    return CodeBlock(**block_info_json)
                except (json.JSONDecodeError, UnicodeDecodeError,
                        TypeError) as e:
                    # A file that is present but cannot be turned into a
                    # block is reported and treated as no block at all.  The
                    # callers already say what that means for them; only the
                    # reason is known here, and it is the part that would
                    # otherwise be lost.
                    #
                    # UnicodeDecodeError is listed separately on purpose: it
                    # is a *sibling* of JSONDecodeError under ValueError, not
                    # a subclass, so a record holding bytes that are not
                    # valid UTF-8 would otherwise escape -- and a hand edit
                    # in an editor defaulting to another encoding produces
                    # exactly that.
                    print("{}: cannot read block info from {}: {}".format(
                        C.col("ERROR", C.Colors.RED), json_filename, e))

        return None

    accumulation_failures: list[AccumulationFailure] | None = None

    def __init__(self,
                 rst_file: str,
                 line_start: int,
                 line_end: int,
                 text: str,
                 language: str,
                 project: str | None,
                 main_file: str | None,
                 gnat_version: list[str],
                 gnatprove_version: list[str],
                 gprbuild_version: list[str],
                 compiler_switches: list[str],
                 classes: list[str],
                 manual_chop: bool | None,
                 buttons: list[str],
                 active: bool | None = None,
                 no_check: bool | None = None,
                 syntax_only: bool | None = None,
                 run_it: bool | None = None,
                 compile_it: bool | None = None,
                 prove_it: bool | None = None,
                 source_files: list[str] | None = None,
                 project_filename: str | None = None,
                 spark_project_filename: str | None = None,
                 project_main_file: str | None = None,
                 text_hash: str | None = None,
                 text_hash_short: str | None = None,
                 effective_sources: dict[str, str] | None = None,
                 extraction: dict[str, Any] | None = None,
                 accumulated_text_hash: str | None = None,
                 accumulated_text_hash_short: str | None = None,
                 accumulation_failures: list[AccumulationFailure] | None = None) -> None:
        """Create a block from parsed declarations or a previously saved record.

        Supplied optional flags and all four digests are retained. When absent,
        run, compile, proof, no-check, and syntax-only flags are derived from
        declarations; active defaults to True. Missing local digests are computed
        from text; missing accumulated digests remain None. This constructor
        does not read or accumulate source files.

        Args:
            accumulation_failures (list, optional): Preceding extraction
                failures in this document and project, in document order. Each
                entry has the failed block's line, text_hash or None, and
                diagnostic message under the keys line, text_hash, and message.
            accumulated_text_hash (str, optional): Saved complete-example
                SHA-512 digest. None leaves the value unavailable until
                extraction prepares the complete inputs.
            accumulated_text_hash_short (str, optional): Saved complete-example
                MD5 reference. None does not fall back to the local body MD5.
            effective_sources (dict[str, str], optional): Recorded names and
                byte digests of the accumulated sources. None means no source
                snapshot has been recorded. source_files instead names only
                the files introduced by this block.
            extraction (dict[str, Any], optional): Information identifying this
                block's source-splitting inputs. Expected entries are key,
                which identifies a cached record, and inputs, which describes
                the text, options, tools, and implementation used. The value
                may be None for older records or when the source-splitting
                inputs could not be identified. The supplied value is retained
                without validation and is excluded
                from checking-result reuse decisions.
        """
        self.rst_file = rst_file
        self.line_start = line_start
        self.line_end = line_end
        self.text = text
        self.language = language
        self.project = project
        self.main_file = main_file
        self.gnat_version = gnat_version
        self.gnatprove_version = gnatprove_version
        self.gprbuild_version = gprbuild_version
        self.compiler_switches = compiler_switches
        self.classes = classes
        self.manual_chop = manual_chop
        self.buttons = buttons
        self.active: bool = active if active is not None else True

        self.no_check: bool = no_check if no_check is not None else \
            any(sphinx_class in [constants.CLASS_ADA_NOCHECK, constants.CLASS_C_NOCHECK]
                for sphinx_class in self.classes)

        self.syntax_only: bool = syntax_only if syntax_only is not None else \
            constants.CLASS_ADA_SYNTAX_ONLY in self.classes

        # The C spellings are paired with the language the way compile_it
        # pairs its own, so that asking for a run by class alone works for C
        # as it already does for Ada.  Without them a c-run block was never
        # run and the check still reported success, and the branch handling
        # c-run-expect-failure could only be reached through a run button.
        self.run_it: bool = run_it if run_it is not None else \
            ((((constants.CLASS_ADA_RUN in self.classes
                or constants.CLASS_ADA_RUN_EXPECT_FAILURE in self.classes)
               and self.language == 'ada')
              or ((constants.CLASS_C_RUN in self.classes
                   or constants.CLASS_C_RUN_EXPECT_FAILURE in self.classes)
                  and self.language == 'c')
              or 'run' in self.buttons)
              and not (constants.CLASS_ADA_NORUN in self.classes
                       and self.language == 'ada')
              and not (constants.CLASS_C_NORUN in self.classes
                       and self.language == 'c'))
        self.compile_it: bool = compile_it if compile_it is not None else \
            self.run_it or \
            ((constants.CLASS_ADA_COMPILE in self.classes and self.language == 'ada')
             or (constants.CLASS_C_COMPILE in self.classes and self.language == 'c')
             or 'compile' in self.buttons)

        prove_buttons: list[str] = ["prove", "prove_flow", "prove_flow_report_all",
                         "prove_report_all"]

        self.prove_it: bool = prove_it if prove_it is not None else \
            (any(b in constants.PROVE_CLASSES for b in self.classes)
             or any(b in prove_buttons for b in self.buttons))

        self.source_files: list[str] = source_files if source_files is not None else \
            list()
        self.project_filename = project_filename
        self.spark_project_filename = spark_project_filename
        self.project_main_file = project_main_file
        self.effective_sources = effective_sources
        self.extraction = extraction
        self.accumulated_text_hash: str | None = accumulated_text_hash
        self.accumulated_text_hash_short: str | None = accumulated_text_hash_short
        if accumulation_failures is not None:
            if not isinstance(accumulation_failures, list):
                raise ValueError("Invalid accumulation failures")
            previous_line = -1
            for failure in accumulation_failures:
                if (not isinstance(failure, dict) or
                        failure.keys() != {"line", "text_hash", "message"}):
                    raise ValueError("Invalid accumulation failure entry")
                line = failure["line"]
                failed_text_hash = failure["text_hash"]
                if (type(line) is not int or not previous_line < line < line_start or
                        (failed_text_hash is not None and
                         (not isinstance(failed_text_hash, str) or
                          re.fullmatch(r"[0-9a-f]{128}", failed_text_hash) is None)) or
                        not isinstance(failure["message"], str)):
                    raise ValueError("Invalid accumulation failure entry")
                previous_line = line
            self.accumulation_failures = accumulation_failures

        # Hash of source-code
        str_text = str(self.text).encode("utf-8")
        self.text_hash: str = text_hash if text_hash is not None else \
            hashlib.sha512(str_text).hexdigest()
        self.text_hash_short: str = text_hash_short if text_hash_short is not None else \
            hashlib.md5(str_text).hexdigest()


class ConfigBlock(Block):
    """Settings read from a ReST source, held as boolean attributes

    Every keyword argument becomes an attribute of the same name, whose
    value is coerced to a boolean by a deliberately asymmetric rule: a real
    ``bool`` is kept as it stands, and anything else is true unless it is
    exactly the string ``"False"``. So ``"false"``, ``"0"`` and the empty
    string are all true, and so is any value that is not a string at all.

    The asymmetry follows the two kinds of caller. Settings normally arrive
    as strings, parsed out of a ``:code-config:`` directive, where
    ``"False"`` is the only spelling of false the directive has; that is
    where the string comparison comes from. A caller that hands over a real
    boolean -- as the extractor does for the settings it starts from --
    means that boolean literally, and comparing it against a string it can
    never equal would silently turn every such setting true.

    Args:
        rst_file (str, optional): The ReST source the settings were read
            from.
        **opts (Any): The settings themselves, coerced as described above.
    """

    def __init__(self,
                 rst_file: str | None = None,
                 **opts: Any) -> None:
        self.rst_file: str | None = rst_file
        self._opts: dict[str, Any] = opts
        for k, v in opts.items():
            # Values normally arrive as strings from a code-config directive,
            # where only "False" means false.  A caller passing a real
            # boolean means it literally, so pass it through instead of
            # comparing it against a string it can never equal.
            setattr(self, k, v if isinstance(v, bool) else v != "False")

    def update(self, other_config: ConfigBlock) -> None:
        self.__init__(**other_config._opts)
