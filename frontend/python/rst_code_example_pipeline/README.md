# rst_code_example_pipeline

The `rst_code_example_pipeline` package checks that code examples in
[reStructuredText](https://docutils.sourceforge.io/rst.html) documents compile,
run, or satisfy the other checks they request. It extracts
[Ada](https://ada-lang.io/) and
[C](https://www.gnu.org/software/c-intro-and-ref/manual/html_node/index.html)
examples into files, then invokes the relevant development tools. Use it when examples
in documentation need the same attention as separately maintained source code.

The package provides three commands:

- [extract-code](#extract-and-check-an-example) reads documents and writes the
  examples and their checking instructions into a build directory.
- [check-code](#extract-and-check-an-example) checks the examples in that
  directory.
- [check-block](#check-one-extracted-example) checks one extracted example.

## Set up the tools

You need [Python](https://www.python.org/) 3.10 or later and a shell that can run
these commands. From this package's root directory, install it in [editable
mode](https://pip.pypa.io/en/stable/topics/local-project-installs/) so changes to its source remain available to the installed commands:

```sh
python3 -m pip install -e .
```

The package invokes installed tools; it does not install a compiler or prover.
For Ada examples, provide [GNAT](https://docs.adacore.com/live/wave/gnat_ugn/html/gnat_ugn/gnat_ugn.html)
for compilation and splitting examples into source files,
[GPRbuild and GPRclean](https://docs.adacore.com/gprbuild-docs/html/gprbuild_ug.html)
for building and cleanup, and
[GNATprove](https://docs.adacore.com/spark2014-docs/html/ug/en/gnatprove.html)
for proof and cleanup. Put their executable directories on
[PATH](https://www.gnu.org/software/bash/manual/html_node/Command-Search-and-Execution.html).
C examples use [GCC](https://gcc.gnu.org/) for compilation.

Review the bundled [toolchain.ini](src/rst_code_example_pipeline/data/toolchain.ini)
before running the commands. It gives the toolchain installation directories
and default versions. The commands create and clear links in its `selected`
directory, so the user running them needs permission to write there. When
examples request a specific installed tool version, the corresponding
`selected` executable directory must precede the default tools on `PATH`.
The [toolchain setup explanation](ARCHITECTURE.md#toolchain-setup) describes
this relationship.

## Extract and check an example

Create a file called `hello.rst` in your current directory with this content:

```rst
Hello example
=============

.. code:: ada run_button project=Hello main=hello.adb

   with Ada.Text_IO; use Ada.Text_IO;

   procedure Hello is
   begin
      Put_Line ("Hello from the example");
   end Hello;

This example writes a greeting.
```

The package reads the `.. code::` block as an Ada example. `project=Hello`
groups its generated files under the name `Hello`, and `main=hello.adb` names
the source file containing the program to run. `run_button` asks the checking
command to build and run the example. These additions are part of this
package's [code-block declarations](ARCHITECTURE.md#code-block-declarations).

From the directory containing `hello.rst`, extract the example and check it:

```sh
extract-code --build-dir test_output hello.rst
check-code --verbose --build-dir test_output
```

Here, the [build directory](ARCHITECTURE.md#extracted-files) is `test_output`.
Extraction creates it and writes `hello.adb`, a generated project file, and
the example's instructions, saved as `block_info.json`. The checking command
reads those instructions, checks the source, builds the program, and runs it.
Its verbose output ends with `TEST SUCCESS` when all requested checks pass.
The program's greeting is saved in `run.log` beside `block_info.json` rather
than printed as the command's normal output. That directory also contains
`build.log` and the saved result, `block_checks.json`.

Keep `test_output` to [reuse earlier check results](#reuse-earlier-results).
After editing `hello.rst`, run extraction again before checking: the checking
commands read the extracted files, not the original document.

## Choose which examples to check

### Save a selection from extraction

The `--extracted_projects` option saves the records of examples successfully
extracted by one command. Pass the same selection to `check-code` when you
want to check only those extracted examples:

```sh
extract-code --extracted_projects test_output/extracted_projects.json hello.rst
check-code --extracted_projects test_output/extracted_projects.json
```

With no `--build-dir`, both commands use the directory containing the
selection, which is `test_output` here. Each extraction command replaces the
selection with records for its current input documents. Outputs from earlier
extractions may remain in the build directory, but this checking command
reads only the selected records. To check everything retained in a build
directory, use `check-code --build-dir test_output` without a selection.

The selection uses [JSON](https://www.json.org/json-en.html). New selections
also describe the selected sources and the saved bytes of each block record.
If extraction rewrites a record after you saved a selection, regenerate that
selection before checking it. A missing, nonregular, or invalid selection
causes checking to fail; an intentionally empty selection checks nothing
and succeeds. The
[selection explanation](ARCHITECTURE.md#selecting-records-for-checking)
describes its fields and support for older files containing only project
names. [Source snapshots](ARCHITECTURE.md#keeping-the-sources-for-each-occurrence)
let repeated examples retain the earlier source declarations they need.

To keep the selection outside the build directory, give both paths:

```sh
extract-code --build-dir test_output --extracted_projects extracted_projects.json hello.rst
check-code --build-dir test_output --extracted_projects extracted_projects.json
```

These commands write and read examples under `test_output`, while the selection
is saved as `extracted_projects.json` in the current directory.

### Check one extracted example

Pass an example's `block_info.json` file to `check-block`. For the single
example above, a shell can find that path without requiring you to type its
generated directory name:

```sh
block_info=$(find test_output -name block_info.json -type f)
check-block --verbose "$block_info"
```

This example assumes `test_output` contains only the greeting example.
For a directory with several examples, choose the desired `block_info.json`
path and pass it as a single argument. `check-block` checks that example even
if its saved instructions mark it inactive; `check-code` skips inactive
examples.

### Extract the block containing a line

Use `--code-block-at` when you want to work on one example in a document.
For `hello.rst` above, line 10 contains the call that writes the greeting:

```sh
extract-code --code-block-at 10 --extracted_projects one_example/projects.json hello.rst
check-code --extracted_projects one_example/projects.json
```

The extractor also processes earlier blocks that supply source files for
the selected block's project. It saves only the selected block's record in
this command's selection. Passing that selection to `check-code` therefore
checks only that example, even if other extracted examples remain in the
build directory.

## Keep track of extracted documents

Extraction maintains a [source inventory](ARCHITECTURE.md#tracking-sources-across-extractions)
in `test_output/.rst_pipeline/inventory.json`. It remembers the records
produced by each document across commands. Replacing a command's selection
file does not discard entries for other documents in this inventory.

Continue the greeting workflow with an explicit selection:

```sh
extract-code --extracted_projects test_output/extracted_projects.json hello.rst
check-code --extracted_projects test_output/extracted_projects.json
```

A successful full extraction marks `hello.rst` complete. This means that
extraction considered the entire document successfully, including when it
contains no supported code blocks. Targeted extraction and extraction with
handled block failures mark it incomplete. A full update can remove older
output for that document even when a project was renamed or removed.
Targeted extraction leaves unselected output in place.

The inventory also records the latest saved checking outcome for each
record that it tracks. You can inspect those summaries with Python from
the directory containing `test_output`:

```sh
python3 - <<'PYTHON'
import json
from pathlib import Path

inventory = json.loads(Path("test_output/.rst_pipeline/inventory.json").read_text())
for source, entry in inventory["sources"].items():
    print(source, "complete:", entry["complete"])
    for record, details in entry["records"].items():
        outcome = details.get("check")
        print(" ", record, "passed:", None if outcome is None else outcome["status_ok"])
PYTHON
```

`True` means the saved check met the example's expectations, including any
expected failure. `False` means it did not. `None` means no checking summary
is recorded. Extraction alone does not create a passing result, and a
summary does not replace the checking command's current-input comparison.
A reused result retains its original checking time. The
[summary explanation](ARCHITECTURE.md#recording-checking-outcomes) describes
these times, earlier successful results, and when summaries are refreshed.

Use a selection to check the intended records after extraction. Without a
selection, `check-code --build-dir test_output` still searches all retained
block records, including older output left by an incomplete run. The
inventory does not limit that search.

If persistent inventory data or its storage path is invalid or unreadable,
`extract-code` and `check-code` report an error. `check-block` encounters
inventory errors when recording a non-skipped outcome; a no-check block
returns without validating inventory. To rebuild without removing the
existing output, extract into a fresh build directory and check its new
selection. See [failure handling](ARCHITECTURE.md#updating-one-source-and-cleaning-older-output)
for what remains after a partial update.

## Extract only documents that need an update

Use incremental extraction when a build directory already contains many
examples and you want to refresh the affected documents. The
[source inventory](#keep-track-of-extracted-documents) is the retained
baseline: a selection from an earlier command is not enough. The command
also refreshes present documents discovered within scope whose baseline
is missing, incomplete, or no longer matches the inputs needed for
extraction.

You can use the greeting example without [Git](https://git-scm.com/). Give the source scope first,
then `--changed-files` and one or more changed paths:

```sh
extract-code --extracted_projects test_output/current.json \
  hello.rst --changed-files hello.rst
check-code --extracted_projects test_output/current.json
```

Here, the scope is the single file `hello.rst`. Naming it as changed
requests full extraction of that document, even if its bytes are unchanged.
To cover a directory, put the documents under `examples/` and use that
directory as the scope:

```sh
extract-code --extracted_projects test_output/current.json \
  examples --changed-files examples/hello.rst
```

Directory scope includes `.rst` files recursively, ignoring suffix case,
plus earlier inventoried source paths in that directory. An explicit file
scope accepts any suffix. All command-line paths are resolved from the
directory where you invoke the command; quote paths containing spaces.
Changed paths must lie within the scope. An existing directory is required
for directory scope; an absent `.rst` file or inventoried source can still
be named to request removal of its earlier output.

In a [Git worktree](https://git-scm.com/docs/gitglossary#def_worktree),
`--since-commit` supplies change hints from a
[commit](https://git-scm.com/docs/gitglossary#def_commit) instead:

```sh
extract-code --extracted_projects test_output/current.json \
  examples --since-commit HEAD~1
check-code --extracted_projects test_output/current.json
```

This compares the commit with the current working tree. It includes
[staged and unstaged changes, plus nonignored untracked source files](https://git-scm.com/docs/git-status#_description).
The scope must remain within that worktree. Paths printed by Git are
resolved from its root internally; the scope you type still uses your
invocation directory. A rename is treated as removal of the old path and
extraction of the new path, with each end limited by scope. Only this mode
requires Git. Its discovery uses tracked and nonignored untracked paths,
plus earlier inventoried sources in scope. For an ignored file that has no
inventory entry yet, use the explicit changed-files mode.

Both modes refresh every present document discovered within scope whose
retained input bytes, saved metadata, extracted files, extractor configuration, or
splitting inputs are incompatible. Missing source-level or per-block
extraction information also requires a refresh. A first incremental run
can therefore establish its own baseline. Compatible unchanged documents
stay in place without reparsing their text or rewriting block information
and checking results. The [incremental-selection explanation](ARCHITECTURE.md#selecting-documents-for-incremental-extraction)
describes these comparisons and tool probes.

Each refreshed document is extracted from its beginning so earlier blocks
supply the sources needed by later ones. Removed sources are cleaned up
using the inventory's saved source and occurrence information; their old
records do not enter this run's selection. Sources outside the scope remain
untouched. A missing source with no recorded or readable older output has
nothing to remove.

Checking the new selection checks only records emitted by this invocation,
so it skips retained unchanged documents. A run with no work writes an
intentional empty selection. A direct build-directory scan still searches
all retained records. Extraction does not run checks or advance checking
timestamps.

`--changed-files` and `--since-commit` are mutually exclusive and cannot be
combined with `--code-block-at`. Add `--force-extraction` to refresh all
present documents discovered within scope and split their blocks again. For ordinary full
extraction, omit both incremental options and supply files rather than
directories.

The command validates incremental scope, Git input, and inventory before
replacing an existing selection. Reported errors during this step leave
that selection untouched and exit with status `1`; invalid option
combinations exit with status `2`. Later extraction or cleanup failures
can leave completed output and a partially populated current selection.
Fix those errors and repeat extraction before checking the intended set.

## Reuse earlier results

Extraction can reuse the source contents obtained by splitting a block,
and checking can reuse saved check results. These are separate caches.

### Reuse source extraction

Keep the build directory and repeat extraction after editing the document:

```sh
extract-code --build-dir test_output hello.rst
```

For unchanged splitting inputs, `extract-code` can load the block's source
contents from `.rst_pipeline/extraction` under `test_output` instead of
splitting again. It still writes those contents into the sources accumulated
for the current occurrence. Missing or changed extracted files are therefore
restored even when splitting is skipped. The [extraction-cache explanation](ARCHITECTURE.md#reusing-source-extraction)
describes which inputs must match and which stored data is checked.

To split the blocks again, bypassing reads from that cache, use:

```sh
extract-code --force-extraction --build-dir test_output hello.rst
```

Successful fresh contents can still be saved in the extraction cache. This
option does not force checking commands to rerun their checks. Conversely,
the checking commands' `--force` option does not repeat source extraction.
An extraction-cache save warning does not by itself invalidate successfully
written example files; future extraction may need to split the block again.

### Reuse check results

When you retain the build directory, `check-code` and `check-block` can reuse
a saved result. Repeating the checking command is enough:

```sh
check-code --verbose --build-dir test_output
```

The command still obtains tool versions, but it can skip the example's
checks when the extracted inputs and saved result are compatible. A reused
failure still fails the command. Changed inputs, unreadable records, missing
checking details, or missing referenced logs cause a fresh check. The
[cache explanation](ARCHITECTURE.md#reusing-a-saved-result) describes what the
comparison covers.

Use `--force` with either checking command to run the requested checks again:

```sh
check-code --force --build-dir test_output
check-block --force "$block_info"
```

The no-check declarations
[ada-nocheck and c-nocheck](ARCHITECTURE.md#code-block-declarations) still skip an example when `--force` is given.

## Limit source line length

The checking commands accept `--max-columns` to enforce a line-length limit
during Ada syntax checking. Zero, the default, leaves the length unchecked.
For an 80-column limit, use:

```sh
check-code --max-columns 80 --build-dir test_output
check-block --max-columns 80 "$block_info"
```

Changing the limit also changes whether a saved result can be reused. This
option does not impose a line-length check on C examples.

## Read diagnostics and exit status

All three commands accept `--verbose` or `-v` to show more information.
The checking commands also accept `--all-diagnostics` or `-A` to print the
compiler diagnostics collected during a fresh check.

- `check-code` and `check-block` exit with status `1` if a checked example
  fails, including when its block information cannot be loaded. They exit
  with status `0` otherwise. Missing or invalid selections, invalid inventory
  state, and failures saving checking summaries also cause status `1` when
  handled by the command. An empty selection is valid.
- `extract-code` exits with status `1` if an attempted block cannot be
  extracted, its declarations fail validation, or an input or selection
  file cannot be processed. An example without a project name
  also fails, as does omitting both output options. A run without extraction
  errors exits with status `0`.
- An invalid command line produces exit status `2` before work begins.

During extraction, each processed block must declare at least one button
indicator, and proof requests must use Ada. Blocks with
[no-check or syntax-only declarations](ARCHITECTURE.md#code-block-declarations)
skip these two validations, but their source extraction must still succeed.

After handling a block error, `extract-code` reports it and attempts later
blocks. It omits the failed occurrence from its selection. The
[recovery explanation](ARCHITECTURE.md#handling-extraction-failures) describes
which output is removed and which sources later blocks receive. Input or
selection-file errors such as failed reads or writes allow later input
files to be attempted. A block without a project name stops extraction
immediately.

If the selection file cannot be initialized, `extract-code` continues
extracting sources without updating that selection, and still exits with
status `1`. A failing run may leave successfully extracted examples. Fix
the reported failures and rerun extraction before checking the intended
selection.

If a tool cannot be started, check its installation and `PATH`. If a saved
result cannot be reused, the checking command tries fresh checks; the mere
presence of `block_checks.json` does not guarantee reuse. Review `build.log`,
`run.log`, or `prove.log` in the affected example's directory for the output
of the phase that failed.

## Development

From the package root, install the optional test dependencies,
[pytest](https://docs.pytest.org/) and
[pytest-cov](https://pytest-cov.readthedocs.io/), then run the suite:

```sh
python3 -m pip install -e '.[test]'
pytest
```

The [pyproject.toml](pyproject.toml) configuration supplies test paths and
coverage options. The full suite needs the Ada tools described in
[setup](#set-up-the-tools). To specify coverage output explicitly, run:

```sh
pytest --cov=rst_code_example_pipeline --cov-report=term-missing tests/
```

For the relationships between the extraction command, checking functions,
and saved files, read the source-checkout
[architecture explanation](ARCHITECTURE.md). Essential API contracts remain
in the source docstrings; the architecture document is a companion for
working on the package and is not included in an installed wheel.
