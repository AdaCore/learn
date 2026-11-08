# How examples become saved check results

The package separates turning documentation examples into files from
checking those files. This lets a user inspect an extracted example or check
it again without parsing the original document. The
[README](README.md#extract-and-check-an-example) shows a complete first example.
This document explains the components that carry out that workflow and decide
whether an earlier result can be reused.

This is documentation for a source checkout. It is not included in an
installed wheel; the source docstrings retain the contracts needed to call
the APIs without it.

## Code-block declarations

A [CodeBlock](src/rst_code_example_pipeline/blocks.py) object describes one
example parsed from a [reStructuredText](https://docutils.sourceforge.io/rst.html)
document. Its fields include the example text, language, project name,
requested checks, and filenames produced by extraction. The parser reads
checking instructions from additions to the `.. code::` directive and its
`:class:` line. A project name groups related examples; dots in that name
become directory separators in the extracted output.

For example, the README's `run_button` requests a build and a run, while
`main=hello.adb` identifies the file that supplies the main program. A
`compile_button` requests a build without a run, and `prove_button` requests
Ada proof checking. Class values such as `ada-run` and `c-run` request a run
for the named language. A run class naming the wrong language is reported
as a failure.

Some declarations limit the work. The `ada-nocheck` and `c-nocheck` classes
skip all checks. `nosyntax-check` suppresses syntax checking, and
`ada-syntax-only` stops after syntax checking. Expected-failure classes,
including `ada-expect-compile-error`, `c-expect-compile-error`, and
`ada-run-expect-failure`, make the specified failure an expected outcome.
They do not make an absent check count as a completed one.

The same object records two digests of the example text: `text_hash` is the
full digest, and `text_hash_short` supplies an extracted directory-name
prefix. Repeated occurrences can use suffixes, as explained under
[source snapshots](#keeping-the-sources-for-each-occurrence).
These fields identify the block text. They do not describe all the files,
tools, and options used in a check; that is the purpose of the separate
[input fingerprint](#identifying-the-inputs-to-a-check).

## Extracted files

The [extract-code command](README.md#extract-and-check-an-example) calls
[extract_projects.analyze_file()](src/rst_code_example_pipeline/extract_projects.py)
for each document. The function parses declarations, splits each example
into source files, and writes those files below the chosen build directory.
An example for project `Hello` can be written under
`projects/Hello/<text_hash_short>/`. The placeholder means the digest stored
on that example. Other occurrences can need a suffix, so readers should
use the emitted paths rather than construct a directory name.

The extractor uses [chop.real_gnatchop()](src/rst_code_example_pipeline/chop.py)
to split Ada compilation units into files. For C, or an Ada example that
requests manual splitting, [chop.manual_chop()](src/rst_code_example_pipeline/chop.py)
reads filename markers such as `!hello.c` and collects the following lines
as that file's contents. A project's `latest` directory collects sources
as extraction processes its blocks, so a later example's directory can
also contain source files supplied by earlier examples of that project.

Beside the sources, the extractor writes `block_info.json`, a
[JSON](https://www.json.org/json-en.html) representation of the example's
`CodeBlock` fields. It generates project and configuration files for the
requested build or proof work. Checking commands read these files rather
than reopening the original document. Running extraction is therefore a
prerequisite after changing a document.

## Keeping the sources for each occurrence

A later example can rely on a declaration introduced by an earlier block
of the same project. Extraction processes a project's blocks in document
order and collects their files. If a later block supplies a file with the
same name, its contents replace the earlier contents for subsequent blocks.
This collection starts again for each input document and each project.

Two blocks with identical text can therefore require different checks.
Consider four successive blocks of one project: a library declaration,
a client that uses it, a changed library declaration, and the same client
text again. The digests of the two client blocks' own text match, but the client must
be checked once with each library version. Giving both clients
one extracted directory would lose one of those source combinations.

An occurrence means one block at its original parsed position in a source
document. For each occurrence it emits, the extractor writes a separate
directory holding the sources accumulated through that point: its source
snapshot. The [identities.source_path() function](src/rst_code_example_pipeline/identities.py)
converts the source filename to an absolute path and resolves symbolic links.
Extraction, selection, and lookup use this normalized path when comparing
source documents. The
[identities.occurrence_id() function](src/rst_code_example_pipeline/identities.py)
calculates `occurrence_id` from the normalized source filename, project,
and the position assigned before active-block selection. Full and targeted
extraction of the same input therefore agree on that identity. Inserting
an earlier parsed block can change the position and therefore the identity.

The [identities.source_snapshot() function](src/rst_code_example_pipeline/identities.py)
reads the source files and maps each distinct filename to a digest of its
bytes. The extractor saves that mapping as `CodeBlock.effective_sources`.
It describes every source file available to the occurrence, while
`CodeBlock.source_files` names only the files introduced by that block.
The [checking input fingerprint](#identifying-the-inputs-to-a-check) includes
these recorded source digests and the actual extracted file contents, but
excludes `occurrence_id`: source location alone does not change a check.

A directory can retain the original `text_hash_short` name. Other
occurrences with that text use names with an occurrence suffix. Callers
should use the emitted record paths or the [lookup function](#finding-a-record-for-a-source-location),
rather than constructing paths from the block text.

[analyze_file()](src/rst_code_example_pipeline/extract_projects.py) compares
a retained directory's recorded source digests with the new snapshot and
reads its actual source files. If sources changed, are missing, or no longer
match their recorded contents, the function replaces that directory's sources
and discards the old checking data. When the existing directory belongs to
this occurrence, is not a symbolic link, and its recorded and actual sources
match with no unexpected source files, the function retains its saved
checking results.
It still writes the current block information and required generated project
files; the checking cache independently decides whether a result is reusable.

If a block fails during this call, `analyze_file()` attempts to discard its
source changes and removes any partially written occurrence directory. It
also removes saved directories whose block information matches the failed
block's normalized source path, project, and occurrence ID. For an older
record without an occurrence ID, the saved source path and project must
match, together with the exact line range. The failed occurrence is omitted
from the selection. After successful recovery, later blocks use the last
successfully accumulated sources. Previously completed occurrences remain
saved. Source recovery or temporary-directory cleanup can fail and leave
partially changed sources; errors reading or removing saved output can also
stop processing. The [recovery explanation](#handling-extraction-failures)
distinguishes the source restoration and output removal steps.

During full extraction, the function removes obsolete occurrence directories
whose saved source path and project match the source and project being
processed. It searches only the projects processed by this call. Targeted
extraction collects sources from preceding blocks for the selected block
and leaves other stored occurrences in place. If one of those preceding
blocks fails, the function still removes its saved occurrence directories
under the matching rules above.

An older directory has only `text_hash_short` as its name, and its saved record
has no `occurrence_id`. The extractor can use it for the current occurrence
when its normalized saved source path and project match. If several blocks
in the current project share that short digest, the saved `line_start` and
`line_end` must also match the current block. If only one block has that
digest, its source lines may have moved. When the extractor uses an older
directory, it writes the current block information, including the occurrence
ID and source snapshot, and replaces its source files as needed.

## Reusing source extraction

Splitting the same block repeatedly can run the same tool on unchanged
text. The [extraction_cache.SourceCache class](src/rst_code_example_pipeline/extraction_cache.py)
lets extraction save those results under the build root's
`.rst_pipeline/extraction` directory. A saved contribution is the ordered
list of filenames and source contents produced by this block alone. It
excludes preceding blocks' accumulated sources. The [README](README.md#reuse-source-extraction)
shows ordinary use and the `--force-extraction` option.

The [extraction_cache.inputs() function](src/rst_code_example_pipeline/extraction_cache.py)
collects the information that must match before those source contents can
be reused: the actual block text, language, splitting mode, compiler
switches, loaded toolchain configuration, and digests of the package files
that implement parsing, splitting, extraction, and toolchain setup. It reads
the text itself rather than trusting the saved text-hash fields. For
compiler-based splitting, it also includes the requested GNAT selection and
the resolved [gnatchop executable](https://docs.adacore.com/gnat_ugn-docs/html/gnat_ugn/gnat_ugn/the_gnat_compilation_model.html#renaming-files-with-gnatchop)
path and first version-output line. Manual splitting needs no executable
version probe. Source location, project, and preceding source contents do
not affect this identity.

[SourceCache.prepare()](src/rst_code_example_pipeline/extraction_cache.py)
calculates a key from that information and reads `<key>.json` from the cache.
It accepts record format version 1, requires matching input information and
key, and checks a nonempty ordered list of source entries. Each entry must
have a basename ending in `.adb`, `.ads`, `.c`, or `.h`, text contents, and
a matching content digest. Missing records or unavailable required input
information cause fresh splitting. Read or validation errors handled by
this method produce a warning and also cause fresh splitting. A cache
directory that resolves outside the build root disables cache reads and
writes; it does not disable extraction.

A reused contribution still passes through [_source_transaction()](src/rst_code_example_pipeline/extract_projects.py).
The helper writes the contribution's source contents into the current
accumulated tree, hashes the resulting files, and installs the tree as
`latest` before yielding to its caller. That caller, [_analyze_file()](src/rst_code_example_pipeline/extract_projects.py),
implements `analyze_file()` and writes the active occurrence's source
directory, generated project files, and block information.
Reusing a block's own files therefore preserves the earlier declarations
needed by this particular occurrence. It also restores missing or changed
extracted source copies. The extractor records the computed key and input
information, when available, in [CodeBlock.extraction](src/rst_code_example_pipeline/blocks.py).
That field describes how splitting inputs were identified; it does not say
that a saved checking result is reusable.

The helper calls [SourceCache.publish()](src/rst_code_example_pipeline/extraction_cache.py)
after the caller's with statement body completes successfully and before
the helper's temporary-directory cleanup. For an active block, that body
has written its sources, generated project files, and block information. An
inactive predecessor can also supply a successful contribution without
emitting its own occurrence record. A new contribution is written through
a temporary file that replaces its cache record; an already reused or
unkeyed contribution needs no write. The method reports its handled write
and validation errors as warnings, so those errors do not reject extracted
output. Publication also precedes the final selection save; a later
failure does not undo a cache record already written.

`--force-extraction` bypasses loading saved contributions, while still
identifying the inputs and allowing freshly split contents to be saved.
The checking commands' [`--force` option](README.md#reuse-check-results)
controls reuse of checking results separately. Their [input fingerprint](#identifying-the-inputs-to-a-check)
excludes `CodeBlock.extraction` and continues to include the actual source
contents and recorded accumulated-source digests.

## Handling extraction failures

For a failed block, restoring accumulated sources and removing saved
occurrence output are separate operations. Restoring the project's `latest`
directory lets later blocks continue with earlier declarations. Removing
the failed occurrence's output prevents consumers from reading its older
saved result as the output of a successful extraction.

Before changing sources, [analyze_file()](src/rst_code_example_pipeline/extract_projects.py)
selects the block's tools and validates its declarations. It requires a
button indicator unless a [no-check or syntax-only declaration](#code-block-declarations)
exempts the block. A [no_button indicator](src/rst_code_example_pipeline/blocks.py)
explicitly requests none of the build, run, or proof actions. Proof requires
Ada unless one of those same exemptions applies. Exempt blocks still need successful source extraction.

The [_source_transaction() helper](src/rst_code_example_pipeline/extract_projects.py)
is a [context manager](https://docs.python.org/3/library/contextlib.html#contextlib.contextmanager).
Its caller uses a with statement: the helper prepares sources before the
body runs and handles recovery if the body raises an error. It backs up the
project's accumulated `latest` directory and prepares a temporary copy with
the block's source changes. The helper obtains this block's source contents
from the extraction cache or by splitting again. The result must contain at
least one file, and each output filename must contain no directory components. After writing
and hashing those files, the helper installs the prepared tree as `latest`.
While that tree is installed, the caller writes the occurrence's source
directory, generated project files, and block information. Only after the
context exits normally does the caller retain the new source filenames and
add the active occurrence to the records emitted by this input file.

Preparation failures leave the preceding `latest` tree untouched. If
installation or the with statement's body fails, `_source_transaction()`
attempts to restore the preceding tree and re-raises the error. If no
preceding tree existed, recovery removes the new tree instead. This helper
restores only `latest`, not an older occurrence directory. Its caller
separately removes partial output and uses [_remove_occurrence()](src/rst_code_example_pipeline/extract_projects.py)
to remove saved directories under the [source, project, and occurrence
matching rules](#keeping-the-sources-for-each-occurrence). A directory rejected
because its saved occurrence ID belongs to another block is preserved,
including during full extraction's cleanup.

These steps do not provide a whole-document rollback. Earlier completed
occurrences remain saved when a later block or final selection write fails.
Errors during restoration can interrupt recovery. Temporary-directory cleanup
after installation can fail without restoring the preceding `latest` tree.
The public `analyze_file()` wrapper restores the caller's working directory,
and its implementation resets selected tools after each block attempt.
Failures in those cleanup operations can also propagate.

The [extract-code command](README.md#read-diagnostics-and-exit-status) combines
returned failure flags across its input documents. It also catches
[OSError](https://docs.python.org/3/library/exceptions.html#OSError),
[ValueError](https://docs.python.org/3/library/exceptions.html#ValueError), and
[TypeError](https://docs.python.org/3/library/exceptions.html#TypeError) from
processing one input file, reports the error, and attempts later files. If
one of those errors occurs while initializing the selection file, the
command continues extraction without selection updates. These failures
produce exit status `1`. A run without extraction errors exits with status
`0`. A missing project name raises [SystemExit](https://docs.python.org/3/library/exceptions.html#SystemExit)
and stops immediately. Other unhandled errors, including build root setup
failures, can also stop the run.

## Selecting records for checking

The [ProjectsList class](src/rst_code_example_pipeline/extract_projects.py)
represents the selection exchanged by extraction and checking. Its
`projects` mapping records project names. Its optional `records` mapping
groups emitted `block_info.json` paths under their normalized absolute
source filenames. Those record paths are relative to the build directory,
even when the selection file is stored elsewhere.

The `extract-code` command starts an empty selection on each invocation,
then adds the emitted records of its current input documents. The
`analyze_file()` API is different: it loads an existing selection and calls
[ProjectsList.replace_records()](src/rst_code_example_pipeline/extract_projects.py)
to replace only the entry for the source it processes. That method leaves
other source entries in place and adopts records from an older project-only
selection before replacing the entry. It changes the in-memory object;
[ProjectsList.to_json_file()](src/rst_code_example_pipeline/extract_projects.py)
is the separate step that writes it.

[check_projects.get_projects()](src/rst_code_example_pipeline/check_projects.py)
interprets a present `records` mapping as literal record paths, rather than
search patterns. It resolves those paths within the build directory,
rejects paths outside it and conflicting source assignments, and checks
repeated references only once. [get_blocks()](src/rst_code_example_pipeline/check_projects.py)
loads each record and confirms that its stored source filename matches the
source named in the selection. Invalid references are reported while valid
references can still be returned for checking.

An empty mapping explicitly selects no records. When an older selection
has no `records` mapping, the checking command instead scans the project
directories named in that selection. Without a selection file argument, the
checking command searches the build directory
for all stored block records. The selected paths determine the records to
consider; `check_projects()` still skips records marked inactive.

## Toolchain setup

The [toolchain_setup.set_toolchain() function](src/rst_code_example_pipeline/toolchain_setup.py)
prepares the installed tools requested by a `CodeBlock`. It reads directories
and versions through [toolchain_info](src/rst_code_example_pipeline/toolchain_info.py),
which loads the bundled [toolchain.ini](src/rst_code_example_pipeline/data/toolchain.ini).
It first removes existing selected-tool links, then creates links for any
explicitly selected versions. The configured `selected` directory must be
writable even when the example uses only default versions, because setup
creates that directory if it is absent.

The tools are subsequently invoked by executable name. To use the links,
the process's
[PATH](https://www.gnu.org/software/bash/manual/html_node/Command-Search-and-Execution.html)
must search selected-tool executable directories before the default tools. The checking function also probes tool versions through
that same environment. The [reset_toolchain() function](src/rst_code_example_pipeline/toolchain_setup.py)
removes selected-tool links even when their targets are missing. Callers
must also account for early returns from the checking function, which do
not all perform that cleanup.

## Running the requested checks

The [check-code command](README.md#extract-and-check-an-example) uses
[check_projects.check_projects()](src/rst_code_example_pipeline/check_projects.py)
to [find selected records](#selecting-records-for-checking) and check active
examples. Without a selection it searches for `block_info.json` files. The
[check-block command](README.md#check-one-extracted-example) instead takes
individual paths and also checks examples marked inactive. Both routes
call [check_code_block.check_block()](src/rst_code_example_pipeline/check_code_block.py),
which performs the work and returns `True` when there is an error.

The function prepares the toolchain and changes into the directory containing
the block information. If the example has a no-check class, `check_block()`
returns without running tools or writing a result. For other examples, the
function obtains tool versions and consults the saved result unless forced to check again.
When it runs fresh checks, it records the following phases:

| Phase name | What the checking function does |
| --- | --- |
| `SYNTAX` | For Ada and C, it invokes the compiler on the example's own source files, unless `nosyntax-check` suppresses this phase. For other languages, it records the phase without invoking a compiler. |
| `BUILD` | It builds a requested Ada or C example. A request to run also requests a build. |
| `RUN` | It runs the Ada or C executable after a successful build if no earlier syntax error prevents execution. An expected compilation failure also suppresses the run. |
| `PROVE` | It invokes the Ada prover when requested, independently of the build. A request for proof in another language is recorded as a failure. |
| `BUTTONS` | It checks the example's declarations, including whether a required expected failure actually happened. |

For a syntax-only example, `check_block()` returns after the syntax-checking
step without running the remaining phases. The `nosyntax-check` declaration
can suppress that step.
For other blocks, `check_block()` still attempts requested builds and proofs
after a syntax failure, but does not run the executable. Diagnostic files such as `build.log`, `run.log`,
and `prove.log` retain command output for the phases that create them.

## Saved results

The [checks.CodeCheck class](src/rst_code_example_pipeline/checks.py) stores
one phase's outcome. Its `status_ok` field says whether that phase met the
example's expectations. Its `returncode` field, when present, stores the
command's actual exit code. For example, a build expected to fail can have
`status_ok=True` and a nonzero `returncode`. The record can also name the
diagnostic log, command, tool version, and time of the phase.

The [checks.BlockCheck class](src/rst_code_example_pipeline/checks.py) groups
the phase records with the overall `status_ok` outcome and the input
fingerprint. Its `checks` dictionary maps phase names to `CodeCheck` objects.
Its `completed_checks` list repeats the sorted phase names, so reuse can
detect a phase entry removed from a saved result. This list is not a list
of every phase an example could request.

After fresh checks, `check_block()` calls
[BlockCheck.to_json_file()](src/rst_code_example_pipeline/checks.py) to write
`block_checks.json` beside `block_info.json`. The timestamps use [time.time()](https://docs.python.org/3/library/time.html#time.time),
which measures seconds since the Unix epoch. Loading the result with
[BlockCheck.from_json_file()](src/rst_code_example_pipeline/checks.py)
restores the phase objects and their fields, including their original
timestamps. Reusing the result does not write a new checking time.

The loader returns `None` when the path is absent or is not a regular file.
It raises errors when a regular file cannot be read, decoded, or converted
to the required objects. `check_block()` catches errors from this loading
step and performs fresh checks. The result-writing method propagates file
and serialization errors to its caller.

## Identifying the inputs to a check

The [cache.input_fingerprint() function](src/rst_code_example_pipeline/cache.py)
computes a digest of the inputs used to decide whether a saved result still
applies. Its caller has already changed into the example's directory. It
includes:

- The `CodeBlock` fields, including the recorded source digests in
  `effective_sources`. The original document path, source line numbers, active
  state, and `occurrence_id` are excluded. [CodeBlock.extraction](src/rst_code_example_pipeline/blocks.py),
  which records the block's source-splitting inputs, is excluded too.
- The contents of the block's named source and project files, plus regular
  files in the current directory ending in `.adb`, `.ads`, `.c`, `.h`, `.gpr`,
  or `.adc`. This also covers accumulated sources from earlier blocks.
- The syntax check's `max_columns` setting.
- The resolved executable path and version string of each relevant tool.
  Ada checks require identities for `gcc` and `gnat`; Ada builds and proofs
  also require `gprbuild`, and proofs require `gnatprove`. C checks require
  `gcc`. The [README's tool descriptions](README.md#set-up-the-tools)
  explain these development tools.
- The contents of [cache.py](src/rst_code_example_pipeline/cache.py),
  [check_code_block.py](src/rst_code_example_pipeline/check_code_block.py),
  [checks.py](src/rst_code_example_pipeline/checks.py), and the shared names in
  [constants.py](src/rst_code_example_pipeline/constants.py), so changes to
  those files also invalidate earlier results.

If a required executable cannot be found, its version is unknown, an input
cannot be read, or serialization fails, the function returns `None`.
`check_block()` still attempts fresh checks; it cannot reuse that result
while its input identity is unavailable. The fingerprint describes the
extracted files available to checking. It does not verify that extraction
has incorporated an edit to the original document.

## Reusing a saved result

The [cache.can_reuse() function](src/rst_code_example_pipeline/cache.py)
compares the current fingerprint with a loaded `BlockCheck` and checks
whether its phase records support reuse. It runs no compiler or prover and
does not read source contents. It checks that:

- The current fingerprint is available and matches the saved fingerprint.
- The overall status and each recorded phase status are Boolean values.
  A saved overall success cannot contain a failed phase.
- The saved `completed_checks` list matches the phase names actually present,
  and the phases required by the current block declarations are present.
- For a block that is not syntax-only, any recorded build has an integer
  command exit code consistent with its status and the example's declared
  expectation of a compilation error. Older build records without that exit
  code cannot be reused for such a block.
- The run phase is present for a runnable Ada or C example unless syntax or
  build checking failed, or an expected compiler error produced a nonzero
  exit code.
- Build and run phases name diagnostic logs, as do Ada proof phases. Every
  referenced log exists as a regular file in the current working directory
  or at the specified absolute path. The function does not inspect log
  contents.

Both passing and failing overall outcomes can be reused. A compatible
saved failure therefore still causes a checking command to fail. An older
record without an input fingerprint can be loaded, but cannot pass this
reuse check. The checking commands' `--force` option bypasses reuse while
continuing to honor no-check declarations.

## Finding a record for a source location

A consumer that displays saved output needs to distinguish repeated blocks
without assuming a directory name. [identities.find_block_directory()](src/rst_code_example_pipeline/identities.py)
searches a project's original text-hash directory and its suffixed variants.
It reads their block information and requires a matching project, normalized
source filename, text digest, and source line range. Exactly one readable
match is required. If there is no match or more than one match, the function
returns `None`, so the consumer can leave output unavailable instead of
choosing arbitrarily.

The caller supplies a line index in the original source document, with zero
for the first line. The saved `line_start` and `line_end` use the same indices;
the lookup includes `line_start` and excludes `line_end`. Relative source
names in older saved records are resolved from the build directory, while
the requested source path is resolved from the caller's working directory.
The function does not run checks, compare `occurrence_id`, or inspect source
contents. Its result identifies a stored record, not proof that extraction
or checking is up to date.
