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

You need [Python](https://www.python.org/) 3.10 or later on a Unix-like system
with [fcntl.flock](https://docs.python.org/3/library/fcntl.html#fcntl.flock), the
[O_DIRECTORY and O_NOFOLLOW file-opening flags](https://docs.python.org/3/library/os.html#os.O_DIRECTORY),
and a shell that can run these commands. The catalog, extraction, and per-example
checking locks use flock to coordinate local processes. Extraction holds one
lock per build directory so concurrent extractors cannot claim the same output
path. From this package's root
directory, install it in [editable
mode](https://pip.pypa.io/en/stable/topics/local-project-installs/) so changes
to its source remain available to the installed commands:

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
[PATH](https://pubs.opengroup.org/onlinepubs/9799919799/basedefs/V1_chap08.html#tag_08_03).
C examples use [GCC](https://gcc.gnu.org/) for compilation.

Review the bundled [toolchain.ini](src/rst_code_example_pipeline/data/toolchain.ini)
before running the commands. It gives the toolchain installation directories
and default versions. The commands prepare temporary subprocess variables and
links to the chosen executables, then remove those links afterward. They do not
change shared `selected` links or your shell's `PATH`. Explicitly requested
versions must provide all commands in their tool family under the configured
installation directory. Default commands can fall back to the remaining inherited
`PATH` when the configured command is unavailable.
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
reads only the selected records. To check all records currently tracked in the build directory's catalog,
use `check-code --build-dir test_output` without a selection.

The selection uses [JSON](https://www.json.org/json-en.html). New selections
also describe the selected sources and the saved bytes of each block record.
If extraction rewrites a record after you saved a selection, regenerate that
selection before checking it. A missing, nonregular, or invalid selection
causes checking to fail; an intentionally empty selection checks nothing
and succeeds. The
[selection explanation](ARCHITECTURE.md#selecting-records-for-checking)
describes its fields and support for older files containing only project
names. With a catalog, those names select current records in the named
project subtrees. Each example retains the earlier source declarations it
needs, so repeated displayed code can be checked against different dependencies.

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

Before updating a selection, extraction prepares every block in the selected
project to determine its current complete examples. A preparation error or
duplicate stops that project's update and preserves its existing examples.
Unselected blocks create no new downloadable directories. Intact existing
examples whose MD5s remain current keep their files and saved logs; obsolete MD5
directories are removed. This also handles editing a block while inserting
new blocks before and after it.

### Find a downloaded example by its public reference

An extracted example lives under `projects/<project>/<MD5>/`, where dots in
its declared project name become directory separators. The 32 hexadecimal
characters are an [MD5 digest](https://docs.python.org/3/library/hashlib.html#hashlib.md5)
of the complete example: relative filenames, exact accumulated file contents,
generated project and configuration files, and the requested build and run
settings. The public reference is scoped by the project location.

For example, two blocks can display the same `print_message.adb` while an
earlier `message.ads` supplies `"First"` for one and `"Second"` for the other.
Their complete examples differ, so extraction gives them different MD5
directories. The `accumulated_text_hash_short` field in each
[CodeBlock description](src/rst_code_example_pipeline/blocks.py) stores its
full public MD5, despite the field's name. Documentation consumers can print
that saved reference beside the example so readers can find the exact
matching directory in a downloadable archive.

The local `text_hash` and `text_hash_short` fields describe only the block's
own text, so both remain equal for these two displayed clients. Extraction
also records `accumulated_text_hash`, the
[SHA-512 digest](https://docs.python.org/3/library/hashlib.html#hashlib.sha512)
of the same complete inputs used for the accumulated MD5. Internal comparisons
use the full accumulated SHA-512; the MD5 names the download directory and is
the reference shown to readers. Both accumulated
fields remain `None` on a newly parsed block until extraction prepares the
complete example; they are not inferred from its local text digests.

Filenames are sorted before hashing. Their UTF-8 names and exact contents
are encoded with explicit byte lengths, so neither enumeration order nor
ambiguous file boundaries affect the input. Absolute checkout paths, source
line numbers, timestamps, logs, results, and the identifier itself are excluded.
[example_bytes()](src/rst_code_example_pipeline/identities.py) describes the
encoding. Moving introductory prose therefore preserves the reference; changing
an accumulated dependency changes it.

Two distinct source blocks in one project must not produce the same complete
example. Extraction reports an error with both source locations rather than
sharing a directory. Re-extracting the same block is valid, and identical
examples in different project locations are valid. If distinct complete inputs
produce the same MD5, extraction reports a collision and preserves the existing
example. The public reference is for lookup; it does not authorize reuse of
checking results.

### Locate saved output for the current text

Consumers displaying saved output can use
[find_block_directory()](src/rst_code_example_pipeline/identities.py) to
locate an example by source document, project, and line range. Pass `None`
for `accumulated_text_hash_short` when its public reference is unknown, then
read that value from the matching `block_info.json`. Hashing only the displayed body
cannot reproduce a reference that includes earlier dependencies.

Supply the optional `text_hash` argument with the full
[SHA-512 digest](https://docs.python.org/3/library/hashlib.html#hashlib.sha512)
of the current UTF-8 block text, including its trailing newline, to require
the saved text to match. Lookup recomputes this digest from the saved `text`
field. It returns a directory only when exactly one record matches; no match
or several matches produce `None`.

Lookup also reads the saved example's source and configuration files and
compares their accumulated SHA-512 with `accumulated_text_hash`. Missing
inputs or a digest mismatch make that record unavailable. A matching MD5
directory name alone is insufficient. Both accumulated fields must be present;
refresh extraction when saved records do not provide them.

Refresh extraction and checking after editing examples. Matching the block's
own body does not establish that earlier declarations, tools, or checking
results remain current.

## Check several examples in parallel

When a build directory contains several examples, use `--jobs N` or `-j N`
with `check-code` to check independent examples concurrently:

```sh
check-code --build-dir test_output --jobs 4
```

The count must be a positive integer. The default, `1`, checks examples in
the calling process. A larger count uses up to that many separate Python
worker processes. Extraction still runs separately. Development tools can
start additional processes or threads, so this count limits checking
workers rather than all activity on the machine.

The command orders examples by project and resolved metadata path, considering
each path once. In parallel mode it collects each example's standard output
and error separately, then prints the results in that order. Messages can
therefore appear after the underlying tool has finished. The original
interleaving between standard output and error is lost.

A failed example still fails the command. Discovery errors, exceptions in a
worker, and missing worker results also fail it and prevent the final
selection refresh. If a check completes and reports failure, `check-code` can
still update the selection's checking summary with that outcome. If a worker
process exits unexpectedly, the pool can leave examples unchecked; completed
results remain saved.

Workers save results to the catalog and update `block_checks.json` as checks
finish. The parent refreshes the build directory's `inventory.json` after the
workers finish. A parallel worker can retry a catalog lock error up to five
times, with delays of 5, 10, 20, 40, and 80 seconds. When retrying a save, the
worker uses the result it already produced.

Both checking commands use a persistent lock at `.rst_pipeline/check.lock`
below each example's metadata directory. This lets independent commands wait
for another check of the same example before loading results or running tools.
Keep the lock file in place while checking processes may use it. The lock does
not coordinate extraction with checking, and waiting has no overall deadline.
If the parent is interrupted, pool shutdown can wait for running workers. Abrupt
worker death can leave external tools running after releasing the lock. The
pipeline does not guarantee safe automatic retry or restoration of changed
files. The
[parallel-checking explanation](ARCHITECTURE.md#checking-independent-examples-in-parallel)
describes the parent, worker, and lock responsibilities.

## Keep track of extracted documents

Extraction maintains a [SQLite](https://www.sqlite.org/about.html) catalog in
`test_output/.rst_pipeline/catalog.sqlite3`. It records which document
produced each current block record and stores full checking results. The
commands use this catalog as the authoritative state across runs. They also
export `inventory.json` and `block_checks.json` so existing tools can read
those JSON files. Replacing a command's selection does not discard catalog
entries for other documents. The [source-inventory explanation](ARCHITECTURE.md#tracking-sources-across-extractions)
describes the records and their separate cleanup information.

Continue the greeting workflow with an explicit selection:

```sh
extract-code --extracted_projects test_output/extracted_projects.json hello.rst
check-code --extracted_projects test_output/extracted_projects.json
```

A successful full extraction marks `hello.rst` complete. This means that
extraction successfully processed the entire document, including when it
contains no supported code blocks. Targeted extraction and extraction with
handled block failures mark it incomplete. A full update can remove older
output for that document even when a project was renamed or removed.
Targeted extraction keeps current unselected examples in the selected project
and removes obsolete MD5 directories. It leaves output from other current
projects in place.

The inventory also records the latest saved checking outcome for each
record that it tracks. You can inspect those summaries with Python from
the directory containing `test_output`:

```sh
python3 - <<'PYTHON'
from rst_code_example_pipeline.catalog import Catalog

sources, _ = Catalog("test_output").sources()
for source, entry in sources.items():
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

Use a selection to check only the records emitted by an extraction command.
Without one, `check-code --build-dir test_output` queries all current records
in the catalog. Directories remembered only for later cleanup are excluded.
When no catalog exists, `check-code` can import legacy inventory and readable
records from older output before checking. Entries inferred for previously
unknown sources are incomplete. Invalid older records are reported rather
than silently omitted. An explicit empty record selection skips this work
and does not create a catalog. The
[adoption explanation](ARCHITECTURE.md#adopting-older-output) describes this
transition.

### Inspect and recover saved state

The [Catalog API](src/rst_code_example_pipeline/catalog.py) can also return
full saved results. For example, list records whose saved overall outcome
failed:

```sh
python3 - <<'PYTHON'
from rst_code_example_pipeline.catalog import Catalog

for row in Catalog("test_output").query_results(status_ok=False):
    print(row["reference"], row["result"].get("checks", {}))
PYTHON
```

The returned phase details describe saved checks; they do not contain log
contents or establish that current inputs still match. Reuse still requires
the [checking cache comparison](#reuse-check-results), including real saved
checking times and referenced log files.

A catalog error makes `extract-code` or `check-code` fail when the affected
state is accessed. `check-block` accesses the catalog for examples it does
not skip; a no-check example still returns without validating it. Once a
catalog exists, older JSON contents cannot override it. Missing or stale
JSON exports can be regenerated from an existing valid catalog:

```sh
python3 -m rst_code_example_pipeline.catalog --build-dir test_output --export
```

This writes inventory and result exports without rechecking examples or
changing their saved times. It does not recreate source files, block
metadata, or logs. A failed export can follow a committed catalog update;
regeneration repairs the export rather than undoing that update. If there
is no catalog, the command fails without creating one.

For interrupted-write recovery and the limits of validation, read
[storage recovery](ARCHITECTURE.md#recovering-catalog-storage-and-exports).
To rebuild unusable state while keeping the existing files for inspection,
extract into a fresh build directory and check its new selection. The
[selected-extraction explanation](#extract-the-block-containing-a-line)
identifies what can remain after a partial update.

## Extract only documents that need an update

Use incremental extraction when a build directory already contains many
examples and you want to refresh the affected documents. Keep the same build
directory across runs. Its
[source inventory](#keep-track-of-extracted-documents) provides the baseline
for selecting documents to refresh. The command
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
records do not enter this run's selection. The command does not refresh or
remove extracted files for sources outside the scope. A missing source with no recorded or readable older output has
nothing to remove.

Checking the new selection checks only records emitted by this invocation,
so it skips retained unchanged documents. A run with no work writes an
intentional empty selection. Checking the build directory without a selection
still queries all current catalog records, including compatible unchanged
documents. Extraction does not run checks or advance checking timestamps.

A script that runs both commands can use a fresh selection filename for each
extraction. If extraction reports a block failure and writes a partial
selection, checking can still process the records in that file. A missing
selection leaves nothing to check for that run. The script can report any
failure from extraction or checking in its exit status.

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

The extractor can still save newly split source contents in the extraction cache
after its output writes succeed. This option does not force checking commands to
rerun their checks. Conversely, the checking commands' `--force` option does not
repeat source extraction. An extraction-cache save warning does not by itself
invalidate successfully written example files; future extraction may need to
split the block again.

### Reuse check results

When you retain the build directory, `check-code` and `check-block` can reuse
a saved result from the catalog, or standalone result JSON when there is no
catalog. Repeating the checking command is enough:

```sh
check-code --verbose --build-dir test_output
```

The command still obtains tool versions, but it can skip the example's
checks when the extracted inputs and saved result are compatible. A reused
failure still fails the command. Changed inputs, missing checking details,
missing actual overall or phase times, or missing referenced logs cause a
fresh check. Catalog errors fail the operation; they do not cause a fallback
to result JSON. Unreadable standalone legacy result JSON can instead cause
a fresh check. The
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
  state, and failures publishing or exporting checking results also cause status `1` when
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

After handling a block error during full extraction, `extract-code` reports it
and attempts later blocks. It omits the failed block from its selection. It
reports an accumulation error for later blocks in the same project and saves
the files it can prepare for them. The checking commands still run the requested
checks on those files for diagnostics and report an overall failure. The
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
