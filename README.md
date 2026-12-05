# learn.adacore.com

Sources for AdaCore's learn.adacore.com website

---

![Typescript Test Suite](https://github.com/AdaCore/learn/workflows/Typescript%20Test%20Suite/badge.svg)
![Sphinx Plugin Tests](https://github.com/AdaCore/learn/workflows/Sphinx%20Plugin%20Tests/badge.svg)
![Sphinx Content Tests](https://github.com/AdaCore/learn/workflows/Sphinx%20Content%20Tests/badge.svg)

## Requirements

This project requires Vagrant and VirtualBox

## Getting started

To setup for development run:

```
$ vagrant up
```

This will spin up two VMs:

- web: Is the build system for the frontend web content. This includes the
webpack build system and sphinx build.

- epub: Is the publishing server. This includes all packages needed to
generate the learn website.

To build and start the development server for the frontend, run:

```
$ vagrant ssh web

# The following commands will be run inside the vm

$ source /vagrant/venv/bin/activate
$ cd /vagrant/frontend
$ pnpm run dev
```

This will run webpack on the typescript and scss, then sphinx for the rst
using `make local` which will point the widgets at 127.0.0.1:8000

You can then point your browser on your host to 127.0.0.1:8080 to see the learn
website being served from vagrant.

### Building a single course or lab (faster dev builds)

By default `pnpm run dev` rebuilds the entire content tree.
If you are working on a single unit you can limit both the Sphinx build and the
watched file set to that unit by setting the `UNIT` environment variable:

```bash
# Inside the web VM, in /vagrant/frontend:
UNIT=courses/intro-to-ada          pnpm run dev
UNIT=labs/intro-to-ada             pnpm run dev
```

You can also invoke the Sphinx step directly without the webpack server:

```bash
make local UNIT=courses/intro-to-ada
```

`UNIT` must be a path relative to the `content/` directory. Every unit with a
`conf.ini` file at its root is supported (all courses, labs, and booklets).
When `UNIT` is unset the behaviour is unchanged: the full site is built.

## Generate content for publishing

To build and start the publishing server, run:

```
$ vagrant ssh epub

# The following commands will be run inside the VM

$ cd /vagrant
$ source venv/bin/activate
$ make site
```

This will build the content for the learn website. You can find it in the
`/vagrant/frontend/dist` directory.

Once you have generated the content for the website, you can test it by coping
the files (from your local clone of the repository) to a temporary folder and
starting a local server. For example:

```bash
LEARN_TEST=$(mktemp -d)

rsync -avz ./frontend/dist/html/       ${LEARN_TEST}/
rsync -avz ./frontend/dist/pdf_books/  ${LEARN_TEST}/pdf_books/
rsync -avz ./frontend/dist/epub_books/ ${LEARN_TEST}/epub_books/
rsync -avz ./frontend/dist/zip/        ${LEARN_TEST}/zip/

rm -r ${LEARN_TEST}/_sources
rm -r ${LEARN_TEST}/_plantuml

( cd ${LEARN_TEST} && python3 -m http.server 8001 )
```

You can then point your browser on your host to 127.0.0.1:8001 to see the learn
website being served from the local Python-based HTTP server.

## Testing the source-code examples

The ReST files found in the [content directory](content) have `.. code:: ada`
blocks that contain source-code examples. To test the expected behavior of
those examples, a test script called `compile_blocks.py` is available, as well
as the `rst_code_example_pipeline` package.

To make use of this test infrastructure, the best approach is to start the
Vagrant publishing server (`epub`). The Python environment is configured
automatically during provisioning.


### Using the `compile_blocks.py` script

Run this section's commands from the `frontend/` directory with the Python
environment activated. The [compile_blocks.py script](frontend/tests/compile_blocks.py)
uses the package's installed [extract-code and check-code commands](frontend/python/rst_code_example_pipeline/README.md#extract-and-check-an-example).
Running `compile_blocks.py --help` displays the help message:

```sh
python3 tests/compile_blocks.py --help
```

To test the code examples from a specific course, select the ReST files from
that course and specify them as arguments to the `compile_blocks.py` script.
For example, to test the
[Introduction to Ada course](content/courses/intro-to-ada), run:

```sh
python3 tests/compile_blocks.py \
  $(find ../content/courses/intro-to-ada/ -name '*.rst')
```


#### Verbose mode

For more verbosity, just add the `--verbose` switch. For example:

```sh
python3 tests/compile_blocks.py \
  --verbose                     \
  $(find ../content/courses/intro-to-ada/ -name '*.rst')
```


#### Parallel checks

Use `--jobs N` or `-j N` to give the checking command a positive worker count.
The default, `1`, checks inline. From `frontend/`, retain the extracted files
and check several course examples with up to four worker processes:

```sh
python3 tests/compile_blocks.py \
  --jobs 4 \
  --keep_files \
  --build-dir test_output \
  $(find ../content/courses/intro-to-ada/ -name '*.rst')
```

The wrapper finishes extraction before checking. Parallel checking reports
separately buffered output and errors in project/record order. The
[source archives generated by the Makefile](frontend/Makefile) exclude
`.rst_pipeline` contents both at the build root and
inside example directories, including the persistent checking locks. See the
package's [parallel workflow](frontend/python/rst_code_example_pipeline/README.md#check-several-examples-in-parallel)
for output, failure, toolchain, and interruption behavior.

#### Keep the build directory

To store the build files in a specific directory, just use the `--build-dir`
switch and specify the directory. Also, use the `--keep_files` switch to
prevent that directory from being deleted after the test is complete. For
example:

```sh
python3 tests/compile_blocks.py \
  --keep_files                  \
  --build-dir test_output       \
  --verbose                     \
  $(find ../content/courses/intro-to-ada/ -name '*.rst')
```


#### Incremental extraction

Retain a build directory to extract and check only documents that need an
update. The wrapper retains it automatically in incremental modes, even
without `--keep_files`. From `frontend/`, select the course directory as
scope and compare it with an earlier [Git commit](https://git-scm.com/docs/gitglossary#def_commit):

```sh
python3 tests/compile_blocks.py \
  --build-dir test_output \
  ../content/courses/intro-to-ada \
  --since-commit HEAD~1
```

For an explicit changed file instead of a Git comparison, use:

```sh
python3 tests/compile_blocks.py \
  --build-dir test_output \
  ../content/courses/intro-to-ada \
  --changed-files ../content/courses/intro-to-ada/chapters/imperative_language.rst
```

Put the source files or directories before `--changed-files` and its path
list. Paths use your invocation directory; quote any that contain spaces.
The retained [source inventory](frontend/python/rst_code_example_pipeline/README.md#keep-track-of-extracted-documents)
is the baseline. Present sources discovered within scope are refreshed
automatically when their saved baseline is missing, incomplete, or
incompatible. A first run can therefore establish that baseline.
Compatible unchanged output stays in place. Refreshed documents are read
from their beginning, and removed sources are cleaned up without scheduling
their older records for checking.

Each wrapper run uses a distinct [selection](frontend/python/rst_code_example_pipeline/README.md#save-a-selection-from-extraction)
filename and checks only the records emitted into it. If extraction fails before writing that selection,
the wrapper skips checking. Handled extraction failures can still leave
successfully emitted records to check; either extraction or checking
failing makes the wrapper fail. Its current selection and retained output
remain in the build directory after an incremental run.

The two incremental options are mutually exclusive and cannot be combined
with `--code-block-at`. Add `--force-extraction` to refresh every present
source discovered in scope and split its blocks again. The package's
[incremental workflow](frontend/python/rst_code_example_pipeline/README.md#extract-only-documents-that-need-an-update)
explains Git comparison, scope, baseline validation, and failures before
selection replacement.

#### Single ReST file

To test a single ReST file, specify just that file instead of multiple ReST
files:

```sh
python3 tests/compile_blocks.py \
  ../content/index.rst
```

#### Single code block

To test just a single code block from the ReST file, use the `--code-block-at`
switch:

```sh
python3 tests/compile_blocks.py \
  --code-block-at=28            \
  ../content/courses/intro-to-ada/chapters/imperative_language.rst
```


#### Maximum number of columns

To check whether a maximum limit of 80 columns per line is respected in the
code examples, use the `--max_columns` switch:

```sh
python3 tests/compile_blocks.py \
  --max-columns 80              \
  ../content/index.rst
```


### Using the rst_code_example_pipeline package

The [rst_code_example_pipeline package](frontend/python/rst_code_example_pipeline) contains the
actual Python modules that are called by the `compile_blocks.py` script. It's
possible to use them directly via the installed entry points:

- `extract-code` extracts all code blocks and stores into the specified
  directory;

- `check-code` checks each code block from the specified directory.

For example, to build the source-code examples from the
[Introduction to Ada course](content/courses/intro-to-ada), run:

```sh
extract-code                                       \
  --build-dir test_output                                \
  $(find ../content/courses/intro-to-ada/ -name '*.rst')

check-code                                         \
  --build-dir test_output
```

For more examples and alternative configurations, please refer to the
[README of the rst_code_example_pipeline package](frontend/python/rst_code_example_pipeline/README.md)

Static documentation builds use
[CodeBlockInfo](frontend/sphinx/code_block_info.py) to locate saved output for
a displayed directive. The renderer supplies the current body's full
[SHA-512 digest](https://docs.python.org/3/library/hashlib.html#hashlib.sha512),
following the local
[`text_hash`](frontend/python/rst_code_example_pipeline/src/rst_code_example_pipeline/blocks.py)
convention, along with its source, project,
and line position. It joins the
body lines, appends a trailing newline, and encodes the result as UTF-8. The
stored block text must produce the same digest.
[Lookup](frontend/python/rst_code_example_pipeline/src/rst_code_example_pipeline/identities.py)
requires the saved block's `text` field to contain a string, encodes that
string as UTF-8, and recomputes its digest before accepting a unique record.
It also checks the saved complete inputs against their accumulated
[SHA-512 digest](https://docs.python.org/3/library/hashlib.html#hashlib.sha512),
`accumulated_text_hash`.
The renderer reads `accumulated_text_hash_short`, the complete-example MD5,
from that record for the printed reference. The local `text_hash` and
`text_hash_short` describe only the displayed body and cannot supply this
reference when earlier declarations contribute dependencies.
The renderer uses this lookup for LaTeX and EPUB output. For HTML, it uses it
when the `.. code::` directive includes
[`no_button`](frontend/sphinx/widget_extension.py), an argument that
suppresses interactive action buttons. Refresh extraction and checking before
rebuilding after edits; a matching body alone does not validate earlier
declarations or compiler results.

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

The repository wrapper has a separate regression suite, covering argument
forwarding and real incremental checks. From `frontend/`, run:

```sh
make test_compile_blocks
```

The package CI job runs both targets. Changes to the wrapper tests, their
fixtures, the Makefile, or the workflow itself also trigger that job.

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
