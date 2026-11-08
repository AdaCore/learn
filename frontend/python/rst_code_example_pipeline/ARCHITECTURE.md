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
full digest, and `text_hash_short` supplies the extracted directory name.
These fields identify the block text. They do not describe all the files,
tools, and options used in a check; that is the purpose of the separate
[input fingerprint](#identifying-the-inputs-to-a-check).

## Extracted files

The [extract-code command](README.md#extract-and-check-an-example) calls
[extract_projects.analyze_file()](src/rst_code_example_pipeline/extract_projects.py)
for each document. The function parses declarations, splits each example
into source files, and writes those files below the chosen build directory.
An example for project `Hello` is written under
`projects/Hello/<text_hash_short>/`. The placeholder here means the digest
stored on that example, not a literal directory name.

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
removes selected paths whose targets exist; it does not remove dangling
links. Callers must also account for early returns from the checking function,
which do not all perform that cleanup.

## Running the requested checks

The [check-code command](README.md#extract-and-check-an-example) uses
[check_projects.check_projects()](src/rst_code_example_pipeline/check_projects.py)
to find `block_info.json` files and check active examples. The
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

- The `CodeBlock` fields other than the original document path, source line
  numbers, and active state.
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
