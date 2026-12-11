# rst_code_example_pipeline

## Introduction

The `rst_code_example_pipeline` package contains scripts to extract, build and
run the code blocks from the ReST files. These are the main entry points:

- `extract-code` extracts all code blocks and stores into the specified
  build directory;

- `check-code` checks each code block from the specified build directory;

- `check-block` checks a single (previously extracted) code block.

Install the package from the repository, in editable mode:
```sh
pip install -e frontend/python/rst_code_example_pipeline
```

The entry points drive an Ada toolchain directly and expect it on `PATH`:
`extract-code` splits an Ada code block with `gnatchop`, and the two checking
commands syntax-check and compile with `gcc`, build with `gprbuild`, clean up
with `gprclean`, and prove with `gnatprove`.


## Simple usage

To build and run the source-code examples from a course, just run
`extract-code` followed by `check-code`. For example, to test
the source-code examples from the
[Introduction to Ada course](../../../content/courses/intro-to-ada), run
the commands from the `frontend/` directory.

```sh
extract-code                                                  \
  --build-dir test_output                                     \
  $(find ../content/courses/intro-to-ada/ -name '*.rst')

check-code                                                    \
  --build-dir test_output
```

When `extract-code` runs, it creates a JSON file called `block_info.json`
for each code block (source-code example) that is extracted from the ReST files.
Without a selection file, `check-code` checks the current active examples
in the build directory. After editing a document, run extraction again
before checking its examples.


When an incremental extraction writes a selection for a subsequent check,
add `--check-unchanged` to include examples from unchanged documents in
the requested scope. The checker can then validate their current inputs.
This works with `--by-content`, `--changed-files` and `--since-commit`. Omit the option
when the selection should contain only records emitted by this extraction.

### Parallel checking

Use `--jobs` (or `-j`) to check independent examples in parallel. The
worker count must be a positive integer and defaults to `1`. The
following command checks the extracted examples with up to four workers.

```sh
check-code --jobs 4 --build-dir test_output
```

A worker's output may appear after its check finishes. For details, see
[parallel checking](ARCHITECTURE.md#checking-independent-examples-in-parallel).


## Exit status

All three entry points report the outcome of a run through their exit status:

- `check-code` and `check-block` exit `1` if any checked code block failed a
  check, and `0` otherwise. A code block that could not be read or checked
  also counts as a failure.

- `extract-code` exits `1` if extraction fails, including when a block has
  no project name or neither `--build-dir` nor `--extracted_projects`
  was given. It exits `0` on success.

An invalid command line is rejected before any work is done, with exit
status `2`.

A failed extraction may still leave extracted files and a partial
selection. Fix the reported errors and rerun extraction before checking
the intended set of examples.


## Verbose mode

All the scripts have a `--verbose` / `-v` switch. For example:

```sh
extract-code                                                  \
  --verbose                                                   \
  --build-dir test_output                                     \
  $(find ../content/courses/intro-to-ada/ -name '*.rst')

check-code                                                    \
  --verbose                                                   \
  --build-dir test_output
```


## JSON file: list of extracted projects

It's possible to store the list of extracted projects into a JSON file and
use that file for checking the projects. For example, to build the source-code
examples from the
[Introduction to Ada course](../../../content/courses/intro-to-ada), run:

```sh
extract-code                                                  \
  --extracted_projects test_output/extracted_projects.json    \
  $(find ../content/courses/intro-to-ada/ -name '*.rst')

check-code                                                    \
  --extracted_projects test_output/extracted_projects.json
```

To build the source-code examples extracted from a single ReST file:

```sh
extract-code                                                  \
  --extracted_projects test_output/extracted_projects.json    \
  ../content/courses/intro-to-ada/chapters/imperative_language.rst

check-code                                                    \
  --extracted_projects test_output/extracted_projects.json
```


### JSON file and build directory

If only `--extracted_projects` is specified without `--build-dir`, then the
build directory corresponds to the path to the JSON file. For example, if
`--extracted_projects test_output/extracted_projects.json` is specified, then
the build directory is `test_output`.

To store the JSON file completely separate from the build directory, use
both `--extracted_projects` and `--build-dir` switches and specify different
paths. For example:

```sh
extract-code                                                  \
  --build-dir test_output                                     \
  --extracted_projects extracted_projects.json                \
  $(find ../content/courses/intro-to-ada/ -name '*.rst')

check-code                                                    \
  --build-dir test_output                                     \
  --extracted_projects extracted_projects.json
```


### Incremental extraction

The repository's `make -C frontend test_content` target compares chapter
contents on each run. To do the same with the installed commands, use the
same build directory for both steps and on subsequent runs.

```sh
extract-code --by-content --check-unchanged \
  --extracted_projects test_output/extracted_projects.json chapters
check-code --reuse-chapters --extracted_projects test_output/extracted_projects.json
```

The first run extracts the chapters and checks their examples. Later runs
skip parsing unchanged chapters when their extraction inputs and files still
match. Checking validates the saved results against the current tools, options
and example inputs. It reports saved failures using the same diagnostics and
exit status as a fresh check. An interrupted run resumes from the completed
examples.

If you also want to explicitly refresh particular documents, put the source
directory before `--changed-files` and list the changed paths inside it.

```sh
extract-code --extracted_projects test_output/extracted_projects.json \
  chapters --changed-files chapters/intro.rst
check-code --extracted_projects test_output/extracted_projects.json
```

In a Git working tree, `--since-commit` finds changed paths by comparing
the specified commit with the current working tree.

```sh
extract-code --extracted_projects test_output/extracted_projects.json \
  chapters --since-commit HEAD~1
check-code --extracted_projects test_output/extracted_projects.json
```

Use one selection mode per extraction. Each can also refresh
documents whose saved output is missing or unusable. Checking the
selection skips unchanged examples that extraction left in place by default.
Pass `--check-unchanged` to extraction to include their records for checking.
See the [incremental extraction][incremental] section for details.


### After renaming a course directory

A retained build records which chapter produced each example. After a course
directory moves, the catalog still refers to its old paths. CI's full
`test_all_content` build cleans them up automatically. To clean up one course
manually, run the following in Bash from the repository root with the pipeline
installed.

```bash
old_course=spark-basics
old_chapter_dir="content/courses/$old_course/chapters"

python3 frontend/tests/retire_missing_chapters.py --chapter-dir "$old_chapter_dir"
```

The script removes catalog entries and verified example output for missing
chapters under `old_chapter_dir`. If the course used `parts/`, pass its former
`parts/` path. The default build directory is `frontend/dist/test_output` and
the default courses root is `content/courses`. Use `--build-dir` or
`--courses-dir` to override either path. By default, cleanup respects
`hidden_contents.txt` alongside the courses root.


### Recovering missing JSON exports

If `.rst_pipeline/inventory.json` or an example's `block_checks.json` is
missing or out of date, the following command regenerates the exports from
a valid catalog.

```sh
python3 -m rst_code_example_pipeline.catalog --build-dir test_output --export
```

The command exports saved data without running the checks again. See
[catalog recovery](ARCHITECTURE.md#recovering-catalog-storage-and-exports)
for details.


## Checking single code blocks

When extracting the source-code examples from the ReST files, a JSON file
called `block_info.json` is created for each code block. It's possible to check
a single code block by using `check-block` and indicating this JSON file.
The examples below use the `Greet` project from the course. The wildcard
finds its `block_info.json` when there is one extracted example. If several
paths match, pass the exact path of the example you want to check.

```sh
greet_dir=test_output/projects/Courses/Intro_To_Ada/Imperative_Language/Greet
check-block \
  "$greet_dir"/*/block_info.json
```


### Forced check

To force checking of a specific code block, use the `--force` switch:

```sh
greet_dir=test_output/projects/Courses/Intro_To_Ada/Imperative_Language/Greet
check-block                                                   \
  --force                                                     \
  "$greet_dir"/*/block_info.json
```


To split the source files again, use `--force-extraction` with
`extract-code`. Use `--force` when checking if you also want to rerun the
checks. See [reusing source extraction][source-reuse].


## Testing single code block

To test just a single code block from an ReST file, use the `--code-block-at`
switch:

```sh
extract-code                                                  \
  --code-block-at=28                                          \
  --extracted_projects test_output/extracted_projects.json    \
  ../content/courses/intro-to-ada/chapters/imperative_language.rst

check-code                                                    \
  --extracted_projects test_output/extracted_projects.json
```


## Style check: maximum number of columns

To ensure that a maximum limit of 80 columns per line is respected in the code
examples, use the `--max-columns` switch.

For example, using `check-code`:

```sh
check-code                                                    \
  --max-columns 80                                            \
  --extracted_projects test_output/extracted_projects.json
```

For example, using `check-block`:

```sh
greet_dir=test_output/projects/Courses/Intro_To_Ada/Imperative_Language/Greet
check-block                                                   \
  --max-columns 80                                            \
  "$greet_dir"/*/block_info.json
```


## Development

### Installing with test dependencies

The package declares an optional `test` extras group that installs
[pytest](https://docs.pytest.org/) and
[pytest-cov](https://pytest-cov.readthedocs.io/).
Install the package in editable mode together with those extras:

```sh
pip install -e ".[test]"
```

### Running the unit tests

Coverage options and test paths are configured in `pyproject.toml`, so a plain
`pytest` invocation from the package root is enough:

```sh
pytest
```

Some modules require an Ada toolchain (GNAT) to be on `PATH`; run the full
suite in an environment where GNAT is available.

To pass coverage options explicitly:

```sh
pytest --cov=rst_code_example_pipeline --cov-report=term-missing tests/
```

#### Running the package's unit tests

The package also has its own pytest-based unit test suite.  Run the whole
suite with `make test_rst_pipeline`, from the `frontend/` directory:

```sh
# Full suite -- the validation run, and the only one
make test_rst_pipeline
```

This needs an Ada toolchain *installation*, not merely a compiler on `PATH`.
The package exists to extract, build and run source-code examples, so the
tests covering that work invoke the toolchain for real -- and some of them
create and remove symlinks under the installation tree configured in the
package's `src/rst_code_example_pipeline/data/toolchain.ini` (`/opt/ada` and
below).  A distribution-packaged GNAT on `PATH`, without that tree, is not
enough: the suite goes red.  This is the only run that validates the
module (the `rst_code_example_pipeline` package).  The epub VM has such an
installation; so does the `pytest` job in
`.github/workflows/rst-code-example-pipeline-ci.yml`, which provisions one
and then runs this same target on a GitHub runner.

For developers working on a machine without an Ada toolchain, a second
target runs just the subset of tests that need no toolchain:

```sh
# Toolchain-free subset -- does not validate the module
make test_rst_pipeline_smoke
```

**This smoke run does not validate the module.**  It compiles nothing, so it
proves nothing about the module's actual job.  Its reach is narrower than
"every test that does not need a toolchain" may suggest: it executes roughly
half of the module's lines and leaves `check_code_block.py`, the file that
drives the toolchain, almost entirely unexecuted.  Ordinary Python inside
the toolchain-facing files -- diagnostic parsing, message formatting,
writing the JSON check report -- is deselected wholesale along with the
tests that cover it, so breaking any of that still leaves the smoke run
green.  A green smoke run must never be mistaken for a passing suite.
Coverage is switched off for it, because a coverage figure measured from a
subset would invite the same misreading.

So before considering a change tested, run the full suite where a toolchain
installation exists: on the epub VM, or on a machine provisioned the way the
CI runner is.  `.github/workflows/install_toolchain.sh` is the specification
for that provisioning -- it reads every path and version from the package's
`toolchain.ini` and unpacks the GNAT FSF builds into that tree.  It is
written for the CI runner (it expects `GITHUB_WORKSPACE`, needs `crudini`,
and exports the `bin` directories through `GITHUB_PATH`), so read it rather
than run it unchanged on a workstation.

Both targets are thin wrappers around `pytest`.  `make` itself runs from
`frontend/`, where the `Makefile` lives -- there is no `Makefile` in the
package directory.  It is the recipes that `cd` into
`frontend/python/rst_code_example_pipeline`; `pytest` runs there.  Without
the Makefile, run the equivalent commands from that directory:

```sh
# Full suite -- the validation run, and the only one
pytest

# Smoke subset -- does not validate the module
pytest -m "not toolchain" --no-cov
```

See the "Development" section of the package README for installation and
usage details.

[incremental]: ARCHITECTURE.md#selecting-documents-for-incremental-extraction
[source-reuse]: ARCHITECTURE.md#reusing-source-extraction
