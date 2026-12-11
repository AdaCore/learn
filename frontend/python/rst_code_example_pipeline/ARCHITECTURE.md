# Architecture of the reStructuredText Code Example Pipeline

The package extracts documentation examples into files and then checks
those files. Saved files let readers inspect an example and run checks
separately from extraction. The pipeline can reuse earlier work at
three points.

- [Incremental extraction](#selecting-documents-for-incremental-extraction)
  can skip an unchanged document when its saved output passes validation.
- [Source extraction](#reusing-source-extraction) can reuse the files split
  from one block when its splitting inputs match a valid cache entry.
- [Checking](#reusing-a-saved-result) can reuse a saved outcome when it
  still applies to the current files, settings, and tools. If the selection
  covers every active example in a [complete chapter](#reusing-a-complete-chapter)
  and each example that needs checking has a reusable result, the checker
  can report the outcomes without starting a worker.

## Pipeline overview

This walkthrough follows the Ada program in `first_steps.rst`.
`extract-code` prepares the files for the example. `check-code` uses
those files to build and run the program and save the outcome.

```mermaid
flowchart LR
    documents["ReST files"] --> extraction("Extraction")
    extraction --> examples["Example files"]
    examples --> checking("Checking")
    checking --> results["Results"]
    extraction -.- catalog[("Catalog")]
    catalog -.- checking
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class documents,examples,results data
    class extraction,checking code
    class catalog store
```

Solid arrows in the diagram show which files or results each stage
receives and produces. Dashed lines connect extraction and checking to
the catalog they share. Rectangles represent files and results, rounded
boxes represent processing steps, and the cylinder represents the catalog.

In diagrams that highlight particular steps, heavier colored borders
mark the steps being discussed. Gray shapes show the surrounding steps.

### The Hello example

The example starts with a ReST document named `first_steps.rst`.
Its code block asks the pipeline to build and run the Ada program `Hello`.

```rst
A first program
===============

.. code:: ada run_button project=Hello main=hello.adb

    with Ada.Text_IO;

    procedure Hello is
    begin
       Ada.Text_IO.Put_Line ("Hello");
    end Hello;

The program writes a greeting.
```

The command examples assume a Unix-like system with Python installed.
From the package directory containing [pyproject.toml](pyproject.toml),
this command installs the package and its command-line tools.

```sh
python3 -m pip install -e .
```

The development tools are installed separately. Their locations come
from [toolchain.ini](src/rst_code_example_pipeline/data/toolchain.ini).
The [toolchain setup](#toolchain-setup) section explains that configuration.

### Extracting examples

Extraction prepares the source files and instructions that the checker
needs. The diagram below expands the **Extraction** box in the first
diagram.

```mermaid
flowchart LR
    select("Select documents") --> parse("Parse blocks")
    parse --> sources("Split or reuse")
    sources --> snapshot("Write snapshots")
    snapshot --> inventory("Save inventory")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,parse,sources,snapshot,inventory code
```

The diagrams in [Extraction](#extraction) highlight the steps each section
explains.

#### Select documents

With `first_steps.rst` in the current directory, this command selects it
for extraction and uses `test_output` as the build directory.

```sh
extract-code --build-dir test_output first_steps.rst
```

On a later incremental run, `extract-code` can read the previous
inventory from the shared catalog to identify the documents that need
work. See [Selecting documents](#selecting-documents).

#### Parse blocks

The parser reads the `.. code::` directive and the Ada body underneath it.
The directive identifies the project as `Hello`, names the main source
file `hello.adb`, and requests a build and a run. The parser keeps those
instructions with the Ada text for the remaining steps. See
[Code-block declarations](#code-block-declarations).

#### Split or reuse

The splitter turns the Ada text into `hello.adb`. When extracting the same
block again, the extractor can load the filename and contents from the
source extraction cache if the block text and splitting inputs still
match. Each cache entry describes the files produced by one block. See
[Reusing source extraction](#reusing-source-extraction).

#### Write snapshots

Extraction writes `hello.adb` and the generated project files to a directory
under `test_output/projects/Hello/`. It writes the checking instructions
to `block_info.json` beside those files. For a block that uses a declaration
from earlier in the same document and project, the directory also contains the
source file for that declaration. The **Example files** box in the first
diagram represents the files that **Checking** reads from this directory. See
[Extracted files](#extracted-files).

#### Save inventory

The **Catalog** in the first diagram is the database stored as
`.rst_pipeline/catalog.sqlite3` under the build directory. Extraction
updates the inventory there to keep a record of which example directory
it wrote for `first_steps.rst`.
Extraction can also write a separate selection file that identifies
which saved examples `check-code` should process. See
[Shared catalog storage](#shared-catalog-storage).

### Checking examples

From the same directory, this command checks the examples in
`test_output` in verbose mode.

```sh
check-code --verbose --build-dir test_output
```

With just the build directory, `check-code` can check all current examples
there. A [selection file](#selecting-records-for-checking) can limit checking
to a specific example.

For `Hello`, checking reads the instructions in `block_info.json` and
uses the sources and project files beside it. A saved result can be reused
when it still applies to the current files, settings, and tools.

On a successful fresh check, `check-code` builds and runs the program, and
`run.log` contains `Hello`. The catalog keeps the outcome, and
`block_checks.json` shows which steps succeeded. The command's verbose
output ends with `TEST SUCCESS` when all requested checks pass. See
[Checking](#checking).

## Extraction

Extraction prepares documentation examples for checking by turning their
declarations and code into source files, generated configuration, and a saved
description. It writes each example's files to its own directory. The inventory
keeps a record of which document supplied each example.

The following diagram highlights extraction within the complete pipeline:

```mermaid
flowchart LR
    documents["ReST files"] --> extraction("Extraction")
    extraction --> examples["Example files"]
    examples --> checking("Checking")
    checking --> results["Results"]
    extraction -.- catalog[("Catalog")]
    catalog -.- checking
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class checking,results,catalog context
    class documents,examples data
    class extraction code
```

The following diagram shows the steps within extraction. The input tells
extraction which ReST documents to read and can limit output to
[one block](#targeted-extraction). If you target the second example in a
chapter, extraction reads the chapter and uses any sources that example
needs from earlier blocks. The optional output is a
[selection file for checking](#selecting-records-for-checking) that lists
the saved record for the second example. In the `Hello` walkthrough,
`check-code` looks up the current example in the catalog and gets the
path to its `block_info.json` there.

```mermaid
flowchart TB
    request["ReST documents and optional block location"]
    request --> select("Select documents")
    select --> parse("Parse blocks")
    sources("Split block or load saved source contents")
    parse -->|Block text and declarations| sources
    sources -->|Named source files| snapshot("Write complete example directory")
    snapshot -->|Saved example descriptions| inventory("Save inventory")
    inventory --> catalog[("Catalog")]
    inventory --> selection["Optional example records for checking"]
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,parse,sources,snapshot,inventory code
    class request,selection data
    class catalog store
```

Source splitting and checking share the [toolchain setup](#toolchain-setup)
described in the checking stage.

### Selecting documents

`extract-code` starts with the ReST files named on the command line.
Without incremental options, it processes each named document. With
`--code-block-at`, only the selected example can have its source and
project files created or rebuilt. Extraction can also refresh the metadata
for an intact unselected example or remove an earlier directory the document
no longer needs. See [Targeted extraction](#targeted-extraction).

#### Selecting documents for incremental extraction

Extracting every document on every run can repeat work for unchanged examples.
Incremental extraction selects documents that need processing and identifies
removed documents whose output needs cleanup. It reads the
[inventory from an earlier run](#tracking-sources-across-extractions) to
compare the current documents and files with what extraction saved.
If a document is unchanged and its saved output passes validation,
`extract-code` keeps that output.

**Diagram focus:** Choose documents before parsing and splitting their blocks.

```mermaid
flowchart LR
    select("Select documents") --> parse("Parse blocks")
    parse --> sources("Split or reuse")
    sources --> snapshot("Write snapshots")
    snapshot --> inventory("Save inventory")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class parse,sources,snapshot,inventory context
    class select code
```

The `extract-code` command uses
[incremental.select()](src/rst_code_example_pipeline/incremental.py) to
choose documents in three modes.

- `--by-content` compares each document's
  [source hash](#information-recorded-for-each-document) with the saved
  value. When the two match, the extractor also checks that the saved
  files and splitting inputs still allow reuse. The course example Make
  targets use this mode through `compile_blocks.py --keep_files`. It
  works outside Git as well.
- `--changed-files PATH ...` takes changed file paths supplied by the caller.
  These paths request a refresh even when their contents are unchanged.
- `--since-commit REV` obtains change hints by comparing a Git commit with
  the current working tree. This includes staged and unstaged changes and
  nonignored untracked source files. Only this mode requires Git.

The positional files and directories tell the command where to look for
new and changed documents and for earlier documents that have disappeared.
An explicitly named file can have any suffix. Under a directory, the
command looks for `.rst` files, ignoring case. All three modes consult the
inventory for earlier paths in scope.

For example, suppose `chapters/` previously contained three extracted
documents. You want to refresh `first_steps.rst`, an extracted file from
`simple_decl.rst` is missing, and `chapter_notes.rst` has been deleted.

```sh
extract-code --build-dir test_output chapters \
  --changed-files chapters/first_steps.rst
```

Only `first_steps.rst` appears after `--changed-files`, but the positional
argument `chapters` brings all three chapters into scope. The extractor
refreshes `first_steps.rst` because you named it and `simple_decl.rst`
because one of its extracted files is missing. It can also clean up the
output that belonged to the deleted `chapter_notes.rst`.

The [Selection](src/rst_code_example_pipeline/incremental.py) object keeps
a record of those decisions. Its `changed` list contains the absolute paths
of the first two chapters, and `removed` contains the path of the third.
Both lists are sorted, and each path has a reason. The extractor reads
each document in `changed` from the beginning. After a successful run it
can save a [complete inventory entry](#information-recorded-for-each-document)
for that document.

Once extraction has restored the missing file, the next run can skip
parsing `simple_decl.rst` if the chapter is unchanged and its saved output
passes validation. The `retained_records` mapping then
lists the paths of its existing example records under `simple_decl.rst`.
Even a chapter with no examples has an entry, with an empty list. If the
parser issued warnings for the chapter, `Selection.warnings` keeps those
messages so the extractor can show them again.

Put the search directory before `--changed-files`, as in the command
above. The option takes the paths that follow it. Use one incremental
mode at a time. These modes are incompatible with `--code-block-at`.

Git discovery includes tracked and nonignored untracked paths. Explicit
changed-files mode discovers files directly in scope. A missing candidate
normally goes into `removed`. One exception is an explicitly named file in
`--by-content` mode. Extraction reports the missing input as an error
and still processes its siblings.
`--force-extraction` selects every present candidate.

For example, suppose `chapters/chapter_notes.rst` existed in `HEAD` but
has since been deleted from the working tree. Run this from the
repository root.

```sh
extract-code --build-dir test_output --since-commit HEAD chapters
```

Git supplies the deleted path as a change hint. The file is absent, so
the command puts its path into `removed`. Git changes outside
`chapters` are outside the search. If you explicitly pass a path outside
the search to `--changed-files`, that mode reports an error.

For candidates without a change hint, the command
[validates earlier extraction output](#validating-earlier-extraction-output)
before deciding whether to reuse it.

The command chooses which documents to extract and which missing documents
need output cleaned up. This happens before it creates the build directory
or writes a selection file. It calls
[Inventory.remove_source()](src/rst_code_example_pipeline/inventory.py)
for each removed document. The
[cleanup rules](#removing-output-for-deleted-documents) explain how that
method protects existing output. Extraction then processes each selected
document from the beginning so earlier blocks can supply files to later
blocks in the same project.

If the extractor skips every chapter, the selection file it writes with
`--extracted_projects` ordinarily has an empty `records` mapping. A
checker reading that file has zero
examples to check. To check the retained examples too, add
`--check-unchanged` to the incremental extraction command that writes the
selection. The extractor then includes their record paths, and the checker
can decide whether the files, tools, and settings still match the saved
results. Either way, the extractor displays any saved parser warnings.

Without a selection file, `check-code` can consider all current examples
in the build directory, including those from unchanged documents. See
[Selecting records for checking](#selecting-records-for-checking).

### Code-block declarations

The declarations on a ReST code block supply the instructions used when the
extractor [parses the block](#extraction) and checking runs the example. They
identify the language and project, select the requested operations, and can
specify a main program or an expected failure. The parser keeps these
instructions with the example's text so later stages can use the declarations
saved during extraction.

**Diagram focus:** Parse the declarations that control extraction and checking.

```mermaid
flowchart LR
    select("Select documents") --> parse("Parse blocks")
    parse --> sources("Split or reuse")
    sources --> snapshot("Write snapshots")
    snapshot --> inventory("Save inventory")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,sources,snapshot,inventory context
    class parse code
```

A [CodeBlock](src/rst_code_example_pipeline/blocks.py) object describes one
example parsed from a
[reStructuredText](https://docutils.sourceforge.io/rst.html) document. It holds
the example text, language, project name, and requested checks. Extraction later
adds the generated filenames. The [Block.get_blocks_from_rst()
parser](src/rst_code_example_pipeline/blocks.py) reads the `.. code::` directive
and its optional `:class:` values to determine how to extract and check the
example.

Extraction processes Ada and C directives and ignores code blocks in
other languages. A supported block selected for extraction must name a
project. If it has no project, `extract-code` stops with an error.
[Checking](#running-the-requested-checks) can also receive a saved or
caller-supplied CodeBlock directly. Such a record can name a language
that ordinary extraction skips.

The `project=` option groups related examples under a common project name.
That name also determines where extraction writes their files. For example,
`project=Examples.Hello` places the examples under `projects/Examples/Hello/`,
with a directory for each part of the name.

The `run_button` option requests a build followed by a run.
The `main=hello.adb` option identifies the source file containing the main
program. The `compile_button` option requests a build without a run, and
`prove_button` requests Ada proof checking. Class values such as `ada-run`
and `c-run` request a run for the named language. During checking, a run
class such as `c-run` causes an error if its language differs from the
block's language.

For the [`Hello` example](#the-hello-example), the parser creates a
CodeBlock with language `ada`, project `Hello`, and main filename
`hello.adb`. It keeps the `run_button` request as `run` in the `buttons`
list and the de-indented Ada program as `text`.

Authors can use the `:class:` line to request particular checks. Put it
immediately below the directive, indented to the same level as the code
body, and leave a blank line before the body. The following declaration
uses `ada-run` to request a run.

```rst
.. code:: ada no_button project=Hello main=hello.adb
    :class: ada-run

    procedure Hello is
    begin
       null;
    end Hello;
```

Unless a block skips all checks or asks for syntax checking only, its
directive needs a button option. In the declaration above, `no_button`
supplies an entry in `buttons` without requesting a build, run, or proof
itself. The `ada-run` class requests the run and its build. A class
alone leaves the button list empty. A block can also use `no_button`
to request syntax checking without requesting a build, run, or proof.

For blocks that reach the [`BUTTONS` phase](#running-the-requested-checks),
pinning a toolchain version requires exactly the `no_button` option.
The following example uses `gnat=16.1.0-1` to choose a release and the
`ada-run` class to request the build and run. The release must be
available under the [toolchain settings](#toolchain-setup).

```rst
.. code:: ada no_button project=Pinned_Hello main=hello.adb gnat=16.1.0-1
    :class: ada-run

    procedure Hello is
    begin
       null;
    end Hello;
```

Proof requests require Ada.

The `ada-nocheck` and `c-nocheck` classes skip all checks.
`nosyntax-check` suppresses syntax checking, and `ada-syntax-only` limits
checking to syntax. Expected-failure classes such as
`ada-expect-compile-error`, `c-expect-compile-error`, and
`ada-run-expect-failure` change the expected outcome of the specified step.

The freshly parsed CodeBlock can be serialized as
[JSON](https://www.json.org/json-en.html). This excerpt shows the
declarations and hash fields for [`first_steps.rst`](#the-hello-example).
Extraction fills in other output fields later. The tool-version entries
come from configuration. With the [zero-based
bounds](#finding-a-record-for-a-source-location) `[4, 12)`, a lookup covers
printed lines 5 through 12 (the blank line after the directive, the program, and
the blank line before the prose). The directive on printed line 4 is outside
that range. In the excerpt, `\n` inside `text` represents a newline:

```json
{
    "rst_file": "first_steps.rst",
    "line_start": 4,
    "line_end": 12,
    "text": "with Ada.Text_IO;\n\nprocedure Hello is\nbegin\n   Ada.Text_IO.Put_Line (\"Hello\");\nend Hello;\n",
    "language": "ada",
    "project": "Hello",
    "main_file": "hello.adb",
    "gnat_version": ["default", "16.1.0-1"],
    "gnatprove_version": ["default", "16.1.0-1"],
    "gprbuild_version": ["default", "26.0.0-1"],
    "compiler_switches": ["-gnata"],
    "classes": [],
    "manual_chop": false,
    "buttons": ["run"],
    "active": true,
    "no_check": false,
    "syntax_only": false,
    "run_it": true,
    "compile_it": true,
    "prove_it": false,
    "text_hash": "b64a44bba069b4724e4a29769c9cbff4833a7a9ab5c20c3f8d54d5dc2c7dcdb662515df089bc4b64890aa9c1fa2e558b490a1caf6d55f2716896053d41f99b72",
    "text_hash_short": "2ac95659bea65632333f6a740d7ada36",
    "accumulated_text_hash": null,
    "accumulated_text_hash_short": null
}
```

The declarations and their derived flags appear together: `buttons` contains
`run`, and both `run_it` and `compile_it` are `true`. These flags describe the
work requested; they do not mean a build or run has happened.

Both accumulated hash fields are `null` because extraction has not yet prepared
the complete example's files and settings. See the
[saved block description](#saving-the-example-description-in-block_infojson)
for values that extraction assigns to the other output fields.
JSON uses `true`, `false`, and `null` where Python uses `True`, `False`,
and `None`.

A CodeBlock has two pairs of hash fields. The local pair describes the
block's own text. The accumulated pair describes the
[complete example](#identifying-a-complete-example), including source files
from preceding blocks, generated configuration, and requested operations:

| Field | Input | Purpose |
| --- | --- | --- |
| `text_hash` | This block's own text. | Used for comparisons with the actual block body. |
| `text_hash_short` | This block's own text. | A compact hash stored alongside `text_hash`. |
| `accumulated_text_hash` | The complete example's encoded files and settings. | Used to verify the complete example described by a saved record. |
| `accumulated_text_hash_short` | The same complete inputs as `accumulated_text_hash`. | An editor or documentation tool can use it with the project path to find the extracted example's directory. |

The CodeBlock constructor keeps any of the four hash values supplied by
its caller. It calculates any missing `text_hash` and `text_hash_short`
values from `str(text).encode("utf-8")`. A missing accumulated value stays
`None` until extraction prepares the complete example and calculates its
hashes.

Both `text_hash_short` and `accumulated_text_hash_short` contain 32
lowercase hexadecimal characters. Their full counterparts, `text_hash`
and `accumulated_text_hash`, contain 128. The pipeline uses
`accumulated_text_hash_short` in directory names and displayed references.
It uses `accumulated_text_hash` to verify the complete example.

For the parsed `Hello` block, `text_hash_short` is
`2ac95659bea65632333f6a740d7ada36`. After extraction, the example's
directory under `projects/Hello/` is named by `accumulated_text_hash_short`,
as shown under [saved results](#saved-results). An editor can use
[record lookup](#finding-a-record-for-a-source-location) to find that
directory for a line in the ReST document. The separate
[checking input fingerprint](#identifying-the-inputs-to-a-check) determines
whether an earlier checking result still applies.

The `active` field tells [targeted extraction](#targeted-extraction)
whether to write an example and include it in the selection for checking.
An inactive package declaration can still supply a source file to a
selected client. The `no_check` field comes from the author's declaration
and tells checking to skip the example's checks.

### Reusing source extraction

Extracting an unchanged block again can repeat the same source-splitting
work. The cache stores the filenames and source contents obtained by
splitting one code block. Extraction can load those saved contents and
combine them with files from earlier blocks to assemble the current example.

**Diagram focus:** Load cached filenames and source contents when compatible.

```mermaid
flowchart LR
    select("Select documents") --> parse("Parse blocks")
    parse --> sources("Split or reuse")
    sources --> snapshot("Write snapshots")
    snapshot --> inventory("Save inventory")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,parse,snapshot,inventory context
    class sources code
```

The [extraction_cache.SourceCache
class](src/rst_code_example_pipeline/extraction_cache.py) lets extraction save
those results under the build root's `.rst_pipeline/extraction` directory. Each
cache file holds an ordered list of filenames and source contents extracted from
one code block. Files from preceding blocks are added when assembling the
complete example.

The cache identifies each entry by a `key` calculated from the block's own
text and splitting settings, the tool identity, and the configuration and
implementation information [described below](#calculating-the-cache-key).
It uses that value as the filename for the cache entry. If the entry is
absent or fails validation, extraction splits the block. The
[cache reference](#source-extraction-cache-reference) shows the contents
of a real entry and explains what extraction validates before loading it.

#### Calculating the cache key

To [reuse source contents](#extraction), extraction first identifies the inputs
that determine how one block is split. The [extraction_cache.inputs()
function](src/rst_code_example_pipeline/extraction_cache.py) returns a mapping
containing:

- `text_hash`, recalculated from the actual block text, together with the
  language, splitting mode, and compiler switches.
- The loaded toolchain configuration: installation paths, default versions,
  and configured version lists.
- For compiler-based splitting, the requested GNAT selection and the resolved
  [gnatchop executable](
  https://docs.adacore.com/gnat_ugn-docs/html/gnat_ugn/gnat_ugn/the_gnat_compilation_model.html#renaming-files-with-gnatchop)
  path. The extractor runs `gnatchop --version` and keeps the first line of its
  output. A `-gnatec` switch can name a file of configuration pragmas
  that affects how `gnatchop` splits the block. The `configuration_pragmas`
  mapping pairs the absolute path with a hash of the file's contents, so
  an edit at the same path changes the key. If the extractor cannot read
  the file, the path is relative, or it cannot identify the inputs to a
  switch, it splits the block again. Manual splitting leaves this mapping
  empty.
- A `revision` mapping containing hashes of tracked package files. These
  make changes to the implementation and bundled configuration part of the
  cache compatibility check.

Manual splitting needs no executable version probe. Source location,
project, and source files from preceding blocks do not affect these cache
inputs.

[SourceCache.prepare()](src/rst_code_example_pipeline/extraction_cache.py)
calculates `key` from the complete `inputs` mapping:

1. Serialize the mapping as JSON with object keys sorted, one space after
   each comma and colon, and non-ASCII characters escaped.
2. Encode that text as UTF-8 and hash the bytes. The result is `key`, a
   string of 128 lowercase hexadecimal characters.
3. Look for `test_output/.rst_pipeline/extraction/<key>.json`.

The block's `text_hash` alone cannot identify the cache entry: the same
text may need different splitting work after a tool or setting changes.
The cache key covers all the splitting inputs. It differs from
[`accumulated_text_hash_short`](#identifying-a-complete-example). That
hash names the complete example directory. Its calculation includes
files from preceding blocks.

The [message walkthrough](#reusing-the-message-example) illustrates how
changes to a block or its splitting inputs can affect the key. Assume
that the other inputs remain the same for each change below.

| Change | Effect on the cache key |
| --- | --- |
| Extract the unchanged document again. | Each block keeps its key; a valid saved entry can supply its source contents. |
| Move a client to another source line or project. | Its key stays the same because location and project are excluded. |
| Replace `"First"` with `"Updated"` in the first declaration. | That declaration gets a different key. Both client blocks keep their shared key because their own text is unchanged. |
| Change a client's compiler switches. | That client gets a different key. |
| Change the resolved `gnatchop` path or version, loaded configuration, or a tracked package file. | The affected splitting inputs change, producing a different key. |

A different key selects a different cache file. Extraction can reuse that
entry if it already exists and passes validation; otherwise it splits the
block again.

#### Forcing extraction or checking

`--force-extraction` bypasses cached source contents and allows successful
fresh splits to be saved. In an
[incremental run](#selecting-documents-for-incremental-extraction), it
also selects every present document in scope, including unchanged ones.

The checking commands' `--force` option requests fresh checks. To decide
whether a saved result still applies, the checker uses an
[input fingerprint](#identifying-the-inputs-to-a-check) that includes the
actual source bytes and the recorded source digests. It omits
`CodeBlock.extraction`, which describes how the files were split.

### Extracted files

Extraction gives checking tools the source and configuration files needed
for an example. It writes code from ReST blocks into named source files and
adds any project or configuration files required by the requested checks.
Each complete example has its own directory, so its files can be inspected
or checked later without parsing the original document again.

**Diagram focus:** Obtain block sources and write the extracted example files.

```mermaid
flowchart LR
    select("Select documents") --> parse("Parse blocks")
    parse --> sources("Split or reuse")
    sources --> snapshot("Write snapshots")
    snapshot --> inventory("Save inventory")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,parse,inventory context
    class sources,snapshot code
```

The `extract-code` command uses [the extraction workflow](#extraction) to turn
documents into example files. It calls [extract_projects.analyze_file()](
src/rst_code_example_pipeline/extract_projects.py) for each document. The
function parses declarations, splits each example into source files, and writes
those files below the chosen build directory. An example for project `Hello` is
written under `projects/Hello/<accumulated_text_hash_short>/`. The directory
name is the block's saved `accumulated_text_hash_short` value, with no
additional suffix. Dots in a project name become directory separators. To find
the example, use the project path together with its short hash. Different
projects can have directories with the same hash.

One ReST block can contain more than one Ada compilation unit. For example,
save this document as `simple_decl.rst`:

```rst
A declaration and its client
============================

.. code:: ada run_button project=Greeting_Demo main=show_greeting.adb

    package Greeting is
       Text : constant String := "Hello";
    end Greeting;

    with Ada.Text_IO;
    with Greeting;

    procedure Show_Greeting is
    begin
       Ada.Text_IO.Put_Line (Greeting.Text);
    end Show_Greeting;

The client prints the text from the package.
```

From that document's directory, extract it with:

```sh
extract-code --build-dir test_output simple_decl.rst
```

Extraction splits the block into two files. It writes the package declaration to
`greeting.ads` and the procedure to `show_greeting.adb`. Both files belong to
this block's example directory below `test_output/projects/Greeting_Demo/`. They
sit beside [block_info.json](#saving-the-example-description-in-block_infojson)
and the generated project files. The directory name comes from the complete
example; use the emitted path or the [lookup
function](#finding-a-record-for-a-source-location) to find it.

The tree below shows where extraction writes the files for
`Greeting_Demo`. The directory named
`627e9167b788d0aec02e1ec5fdd6eec2` holds this example.

```text
test_output/projects/Greeting_Demo/
|-- latest/
|   |-- greeting.ads
|   `-- show_greeting.adb
`-- 627e9167b788d0aec02e1ec5fdd6eec2/
    |-- greeting.ads
    |-- show_greeting.adb
    |-- main.gpr
    |-- main.adc
    `-- block_info.json
```

The `latest` directory holds the project's accumulated sources while extraction
works through the document. The digest directory keeps the sources for this
particular example, together with the files needed to check it later. Checking
results and logs appear only after [checking runs](#saved-results). The build
root also contains [catalog and cache
files](#storing-the-inventory-and-checking-results-in-the-catalog), outside this
project directory.

Both directories contain the extracted `greeting.ads`:

```ada
package Greeting is
   Text : constant String := "Hello";
end Greeting;
```

Their `show_greeting.adb` contains the client from the same ReST block:

```ada
with Ada.Text_IO;
with Greeting;

procedure Show_Greeting is
begin
   Ada.Text_IO.Put_Line (Greeting.Text);
end Show_Greeting;
```

The extractor uses [chop.real_gnatchop()](src/rst_code_example_pipeline/chop.py)
to split Ada compilation units into files. Add `manual_chop` to an Ada
`.. code::` directive to supply filenames yourself. For C, the extractor
always uses [chop.manual_chop()](src/rst_code_example_pipeline/chop.py).
In this block, each line beginning with `!` names the file that receives
the lines below it, up to the next marker.

```rst
.. code:: c run_button project=Hello_C main=hello.c

    !hello.h
    #define GREETING "Hello"
    !hello.c
    #include "hello.h"
    #include <stdio.h>
    int main(void) {
        puts(GREETING);
        return 0;
    }
```

`hello.h` contains the `#define` line. `hello.c` contains the two includes
and the function. Extraction uses each marker to name the next file and
leaves the marker line out of its contents.

The project's `latest` directory accumulates these files as extraction
processes its blocks. A later example can therefore use sources supplied by
earlier examples of the same project.

For the Ada example in `simple_decl.rst`, the generated `main.gpr`
tells the builder to use `show_greeting.adb` as the main program and
sets the compiler switches. The file begins with a newline before
`project Main is` and ends with a newline after `end Main;`.

```gpr
project Main is

   for Main use ("show_greeting.adb");

   package Compiler is
      for Default_Switches ("Ada") use ("-g", "-O0");
      for Switches ("Ada") use ("-gnata");
   end Compiler;

   package Builder is
      for Default_Switches ("Ada") use ("-g");
      for Global_Configuration_Pragmas use "main.adc";
   end Builder;

end Main;
```

The `main.adc` file supplies configuration pragmas through that project.
For this example, all six restrictions are commented out. The file begins
with a newline and ends with a newline after the last comment.

```ada
--  pragma Restrictions (No_Specification_of_Aspect => Import);
--  pragma Restrictions (No_Use_Of_Pragma => Import);
--  pragma Restrictions (No_Use_Of_Pragma => Interface);
--  pragma Restrictions (No_Use_Of_Pragma => Linker_Options);
--  pragma Restrictions (No_Dependence => System.Machine_Code);
--  pragma Restrictions (No_Dependence => Machine_Code);
```

The [write_project_file()
function](src/rst_code_example_pipeline/extract_projects.py) generates both
files. A proof request creates `main_spark.gpr` and `main_spark.adc`, with the
proof configuration. They are absent from this example because it requests a
build and a run.

#### Saving the example description in block_info.json

Checking an extracted example requires its source files and the
instructions from its ReST directive. Saving those instructions in
`block_info.json` alongside the files lets later checks use the original
declarations without parsing the document again.

**Diagram focus:** Save the example description alongside its source snapshot.

```mermaid
flowchart LR
    select("Select documents") --> parse("Parse blocks")
    parse --> sources("Split or reuse")
    sources --> snapshot("Write snapshots")
    snapshot --> inventory("Save inventory")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,parse,sources,inventory context
    class snapshot code
```

In `simple_decl.rst`, `run_button` requests a build followed by a run, and
`main=show_greeting.adb` selects the main program. Other examples can request
different checks or declare that a particular failure is expected.

When extraction [writes the example directory](#extraction),
[analyze_file()](src/rst_code_example_pipeline/extract_projects.py) saves its
[CodeBlock description](#code-block-declarations) as `block_info.json` beside
its source files. The JSON contains this block's original text and checking
instructions, the filenames it introduces, and the digests of all sources in its
[snapshot](#keeping-the-sources-for-each-example). To read the bytes of [an
inherited source](#using-a-declaration-from-an-earlier-block) such as
`message.ads`, open the file beside `block_info.json`.

The [check-code command](#running-the-requested-checks) and
[check-block command](#running-the-requested-checks) use this saved
description to check an extracted example later without parsing the ReST
document again. After changing a document, run extraction again to refresh
both the sources and their description. The outcomes of checking go into a
separate [block_checks.json result file](#saved-results).

For a document stored as `/work/examples/simple_decl.rst`, the following
excerpt shows its saved description after extraction. The `/work/examples`
path is illustrative. Values such as `<greeting source digest>` label computed
digests; they are not literal values written by the extractor:

```json
{
    "rst_file": "/work/examples/simple_decl.rst",
    "project": "Greeting_Demo",
    "main_file": "show_greeting.adb",
    "source_files": ["greeting.ads", "show_greeting.adb"],
    "project_filename": "main.gpr",
    "spark_project_filename": null,
    "project_main_file": "show_greeting.adb",
    "text_hash": "9a2d6d60b64f3569f36b317bb3598f804e4a5a11f7bbc3f0fe96bb0219ff77ac09df902b81f5db6e485707aebdccdfc7fb0598179b777c81cd9d81e68dbc68b2",
    "text_hash_short": "3d783e15e74fe067f9674af879867f63",
    "accumulated_text_hash": "87a66df135ef12e2afddcb37d181f2fdba3e8644f6201c041df4be659c474be7f9382e73219d1e7037f7c7b82c47084c8ec2c43716f9971a3abf80baf69a737a",
    "accumulated_text_hash_short": "627e9167b788d0aec02e1ec5fdd6eec2",
    "effective_sources": {
        "greeting.ads": "<greeting source digest>",
        "show_greeting.adb": "<client source digest>"
    }
}
```

The full file also contains the text, tool selections, and checking
flags shown in the earlier CodeBlock example. The table explains the fields
shown above and the fields for splitting and recovery.

| Field | Meaning |
| --- | --- |
| `rst_file` | The source document that supplied the example. |
| `project` | The project that groups this example with related blocks. |
| `main_file` | The main filename declared by the directive's `main=` option. |
| `source_files` | The files introduced by this block alone. |
| `project_filename` | The generated build project file, `main.gpr` in this example. |
| `spark_project_filename` | The generated proof project file. It remains `null` here because no proof was requested. |
| `project_main_file` | The main program selected for running. For a run, extraction uses the declared `main_file` or, if absent, the last file introduced by the block. A block that only requests compilation has no selected main program. |
| `text_hash` | The hash of this block's own text. |
| `text_hash_short` | The compact hash of this block's own text. |
| `accumulated_text_hash` | The hash of the [complete example](#identifying-a-complete-example), used for internal verification. |
| `accumulated_text_hash_short` | The compact hash of the encoded files and settings. For a complete example, it is the public reference and directory name. |
| `effective_sources` | Every source file available to this example, mapped to its byte digest. It includes files supplied by preceding blocks of the same project. |
| `extraction` | The splitting inputs and their cache key when known, or `null` otherwise. It is omitted from this excerpt; the [cache and metadata excerpts](#loading-and-validating-a-cache-entry) show how the field refers to a separate file containing the cached source text. |
| `accumulation_failures` | A list of dictionaries describing failures in preceding blocks when extraction saved this block for [diagnostic checking](#continuing-after-a-block-fails). |

### Keeping the sources for each example

An example can use source files introduced by preceding blocks in the same
document and project. Extraction gathers those files with the files
introduced by the current block. Each example keeps its own copy of the
accumulated sources, so redefining a file later in the document does not
change the dependencies already saved for earlier examples.

**Diagram focus:** Assemble the sources available to each example.

```mermaid
flowchart LR
    select("Select documents") --> parse("Parse blocks")
    parse --> sources("Split or reuse")
    sources --> snapshot("Write snapshots")
    snapshot --> inventory("Save inventory")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,parse,sources,inventory context
    class snapshot code
```

#### Using a declaration from an earlier block

A document can present a package declaration in one code block and a client
in another. When both blocks belong to the same project, extraction carries
the declaration forward so the client can be checked as a complete program.

**Diagram focus:** Include preceding declarations in the current snapshot.

```mermaid
flowchart LR
    select("Select documents") --> parse("Parse blocks")
    parse --> sources("Split or reuse")
    sources --> snapshot("Write snapshots")
    snapshot --> inventory("Save inventory")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,parse,sources,inventory context
    class snapshot code
```

Extraction processes a project's blocks in document order and collects
their files. If a later block supplies a file with the
same name, its contents replace the earlier contents for subsequent blocks.
For each project the extractor processes, it clears the project's `latest/`
directory before the pass that writes examples. If two documents use
`Messages` in the same build directory, `projects/Messages/latest/`
contains the second document's accumulated sources after its full extraction
finishes successfully. The first document's saved examples have their own
directories and still carry their original sources.

For example, save the following content as `message_versions.rst`. Its first
block declares the `Message` package, and its second block uses that package.
Both blocks belong to project `Messages`. The declaration uses
[compile_button](#code-block-declarations) to request compilation without
execution. The client uses `run_button` to request a build and a run:

```rst
Two versions of a message
=========================

.. code:: ada compile_button project=Messages

    package Message is
       Text : constant String := "First";
    end Message;

The first client uses the first declaration.

.. code:: ada run_button project=Messages

    with Ada.Text_IO;
    with Message;

    procedure Print_Message is
    begin
       Ada.Text_IO.Put_Line (Message.Text);
    end Print_Message;

The client prints the text from the preceding declaration.
```

From the document's directory, extract and check these two blocks:

```sh
extract-code --build-dir test_output message_versions.rst
check-code --build-dir test_output
```

Extraction collects the sources in this order. The buttons tell `check-code`
which actions to perform for each block:

| Block | Files introduced by this block | Files available to this example | Requested action |
| --- | --- | --- | --- |
| Package declaration | `message.ads` | `message.ads` | Compile the package. |
| Client program | `print_message.adb` | `message.ads` and `print_message.adb` | Build and run the client. |

The package block needs no main program. Its generated `main.gpr` therefore
has no `for Main use` attribute. The client's project file selects a main
program because the client requests execution.

For a runnable block without an explicit `main=` option, extraction selects
the last file introduced by that block as its main program. This client
introduces only `print_message.adb`, so it is selected automatically.

The client's extracted directory also receives the earlier `message.ads`.
The build can therefore resolve `with Message;`, and the client's `run.log`
contains:

```text
First
```

Both blocks must be in the same document and project for this accumulation
to apply. Putting the client in another document, or assigning it to another
project, starts a separate collection that does not inherit `message.ads`.

#### Repeating a client after changing the package

Identical client text can depend on different versions of a package.
Extend the example to four successive blocks: the package declaration, its
client, a changed package declaration, and the same client text again. Both
`text_hash` and `text_hash_short` match for the clients, but each client must
be checked with the package version that precedes it. Giving both clients
one extracted directory would lose one of those source combinations.

**Diagram focus:** Write a separate snapshot for each client context.

```mermaid
flowchart LR
    select("Select documents") --> parse("Parse blocks")
    parse --> sources("Split or reuse")
    sources --> snapshot("Write snapshots")
    snapshot --> inventory("Save inventory")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,parse,sources,inventory context
    class snapshot code
```

Append the following content to the same `message_versions.rst` document,
after its final prose paragraph. The new declaration supplies another
`message.ads` and requests compilation again. The repeated client still
belongs to project `Messages`:

```rst
.. code:: ada compile_button project=Messages

    package Message is
       Text : constant String := "Second";
    end Message;

The client text is repeated without changes.

.. code:: ada run_button project=Messages

    with Ada.Text_IO;
    with Message;

    procedure Print_Message is
    begin
       Ada.Text_IO.Put_Line (Message.Text);
    end Print_Message;

Each client must use the declaration that precedes it.
```

From the document's directory, extract the updated document into the same
build directory and check all four blocks:

```sh
extract-code --build-dir test_output message_versions.rst
check-code --build-dir test_output
```

The first client's `run.log` contains `First`, and the second client's
`run.log` contains `Second`. Both client directories contain a file named
`print_message.adb` with identical contents. Their copies of `message.ads`
differ. All four blocks have their own directories, named by
`accumulated_text_hash_short`, under the same
`test_output/projects/Messages/` project root. The following tree lists the
client files and abbreviates the contents of `latest` and the two
package-declaration directories with `...`:

```text
test_output/projects/Messages/
|-- latest/...
|-- 4f1933d7b96ca89439723e97e9bd9bd3/...
|-- ce061aa62ba892cd0d1c77d58f09c307/
|   |-- message.ads
|   |-- print_message.adb
|   |-- main.gpr
|   |-- main.adc
|   |-- block_info.json
|   |-- block_checks.json
|   |-- build.log
|   `-- run.log
|-- 624788d172409344496bf89277a60f63/...
`-- 2b15bdec61fb4a59827edeac72c29312/
    |-- message.ads
    |-- print_message.adb
    |-- main.gpr
    |-- main.adc
    |-- block_info.json
    |-- block_checks.json
    |-- build.log
    `-- run.log
```

The third block's directory (`624788d172409344496bf89277a60f63`) contains
the new `message.ads` and the earlier `print_message.adb`. Extraction
processes the blocks in document order and keeps the latest version of
every file introduced so far in `Messages`, regardless of Ada dependencies.

Each client directory uses its block's saved `accumulated_text_hash_short`
value.
The first client's `accumulated_text_hash_short` is
`ce061aa62ba892cd0d1c77d58f09c307`;
the second client's is `2b15bdec61fb4a59827edeac72c29312`.
These values cover the complete files and
settings shown here, including the configured version selections; changing
those inputs can change the values.

In the first client's `message.ads`, the package is:

```ada
package Message is
   Text : constant String := "First";
end Message;
```

In the second client's copy, it is:

```ada
package Message is
   Text : constant String := "Second";
end Message;
```

The client source remains the same in both directories. Each `main.gpr`
selects `print_message.adb`; each `block_checks.json` describes that
example's [checking outcome](#saved-results). The following array compares
excerpts from the two clients' `block_info.json` files, in document order.
The four block hashes are shown in full. The file-digest labels stand for
hashes stored in `effective_sources` for the individual source files:

```json
[
    {
        "text_hash": "ed837604a54aca3c20d3cac003b961e3af665f69f55c5720103f3d463637ca2e83ee545a68dce69bb55f6a43eb66c0d76153b88675fd440ead3439d1c6ff91f4",
        "text_hash_short": "53e7cab7811891cb4a03937b98779db0",
        "accumulated_text_hash": "bedce41a846fc3d25c08165332b9d809eb6f64087c818b03f35238999ff48c9ca5af06a75df86e869a013b461916ab6302c87a5f0442049c1e19e021c84d64d0",
        "accumulated_text_hash_short": "ce061aa62ba892cd0d1c77d58f09c307",
        "source_files": ["print_message.adb"],
        "effective_sources": {
            "message.ads": "<First declaration digest>",
            "print_message.adb": "<shared client digest>"
        }
    },
    {
        "text_hash": "ed837604a54aca3c20d3cac003b961e3af665f69f55c5720103f3d463637ca2e83ee545a68dce69bb55f6a43eb66c0d76153b88675fd440ead3439d1c6ff91f4",
        "text_hash_short": "53e7cab7811891cb4a03937b98779db0",
        "accumulated_text_hash": "7cb26f8c41cf7e08d2280aa750a6295a1b9b96cae7338c2299b46b692f0a6d4b36f713b0d7c698a529a557f2a588c36a1990a873e915ea04d39e4cc99c7d4ca0",
        "accumulated_text_hash_short": "2b15bdec61fb4a59827edeac72c29312",
        "source_files": ["print_message.adb"],
        "effective_sources": {
            "message.ads": "<Second declaration digest>",
            "print_message.adb": "<shared client digest>"
        }
    }
]
```

> **Note:** The [checking fingerprint](#identifying-the-inputs-to-a-check)
> includes the contents of `message.ads` as well as the client's own code.
> These two examples therefore have different checking fingerprints as well as
> different `accumulated_text_hash_short` values. A saved checking result for
> one package version cannot be reused for the other.

In the JSON array above, both `text_hash_short` entries contain
`53e7cab7811891cb4a03937b98779db0`, and both `text_hash` entries also match:
the displayed client bodies are identical. The `accumulated_text_hash`
entries differ because the complete examples contain different declarations.
The `accumulated_text_hash_short` entries also differ:
`ce061aa62ba892cd0d1c77d58f09c307` identifies the first complete example and
`2b15bdec61fb4a59827edeac72c29312` identifies the second. Both
`print_message.adb` entries show the same digest label because the client
source files have the same contents. The `message.ads` entries show different
digests because the clients use different package versions.

Both clients use the same `print_message.adb`. They print different
greetings because they use different copies of `message.ads`. The
following diagram shows the output of checking both clients.

```mermaid
flowchart TB
    first["message.ads: Text is First"] --> snapshot1["First client snapshot"]
    client["Identical print_message.adb text"] --> snapshot1
    second["message.ads: Text is Second"]
    second --> snapshot2["Second client snapshot"]
    client --> snapshot2
    snapshot1 --> checking1("check_block()")
    snapshot2 --> checking2("check_block()")
    checking1 --> output1["run.log contains First"]
    checking2 --> output2["run.log contains Second"]
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a
    class first,client,second,snapshot1,snapshot2,output1,output2 data
    class checking1,checking2 code
```

To share the extracted examples, you can package the `test_output/` directory
in an archive file, such as a ZIP or tar file. Including both client
directories in that archive preserves each program together with the version
of `message.ads` it uses. Showing each example's saved
`accumulated_text_hash_short` value beside its code in the documentation lets
readers find the matching directory under `projects/Messages/`.

After unpacking on another machine, readers can inspect the saved files
at those same relative paths. For
[lookup by source location](#finding-a-record-for-a-source-location),
supply the source path saved in `block_info.json`. An absolute path in
that record still names the original location. To check the unpacked
examples, point `check-code --build-dir` at the unpacked build directory
and configure the required tools on that machine. Checking reads the
extracted sources and can decide anew whether a saved result is reusable.
It does not need to reopen the original ReST document.

#### Assembling the complete example

The following diagram shows how extraction reconstructs one example's
sources. Both paths in the diagram combine the current block's files with
the preceding blocks' files:

```mermaid
flowchart TB
    block["ReST block"] --> lookup{"Reuse files?"}
    lookup -->|Yes| reuse("Load saved files")
    lookup -->|No| split("Split block")
    reuse --> combine("Assemble sources")
    split --> combine
    preceding["Earlier files"] --> combine
    combine --> snapshot["Source snapshot"]
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a
    class block,preceding,snapshot data
    class lookup,reuse,split,combine code
```

[_source_transaction()](src/rst_code_example_pipeline/extract_projects.py)
writes this block's files into a working directory containing the earlier
blocks' sources. Cached files and freshly split files enter at that same
step. The helper hashes the resulting files and makes the working
directory the project's `latest` directory.

[_complete_example()](src/rst_code_example_pipeline/extract_projects.py)
copies the accumulated sources from `latest` to a temporary directory,
generates the project and configuration files, and calculates both
accumulated hashes. For an active block,
[_analyze_file()](src/rst_code_example_pipeline/extract_projects.py)
uses `accumulated_text_hash_short` to choose the example directory and
writes its files and description there.

For example, if a client directory lacks `message.ads`, the earlier package
declaration supplies it during extraction, from its own cache entry or by fresh
splitting. Combining that file with the client's cached `print_message.adb`
supplies both sources to the temporary directory. When extraction [checks the
existing directory](#updating-previously-extracted-examples), it finds the
missing file and rebuilds the accepted client directory from the prepared files.

When the extractor can identify this block's splitting inputs, it keeps
them with their cache key in
[CodeBlock.extraction](src/rst_code_example_pipeline/blocks.py).
Checking separately decides whether it can reuse an earlier checking result.

#### Identifying a complete example

An extracted example needs a reference that identifies its saved files and
requested settings. In the repeated-client example, this must distinguish
the two package versions even though the client text is identical.

A complete example consists of the sources accumulated through the current
block, the generated project and configuration files, and the declarations
that say how to use those files.

**Diagram focus:** Calculate a public reference from the complete files and
settings.

```mermaid
flowchart LR
    select("Select documents") --> parse("Parse blocks")
    parse --> sources("Split or reuse")
    sources --> snapshot("Write snapshots")
    snapshot --> inventory("Save inventory")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,parse,sources,inventory context
    class snapshot code
```

To calculate the accumulated hashes, the pipeline combines the example's
settings, relative filenames, and file contents into a single sequence of bytes.
The [identities.example_bytes()
function](src/rst_code_example_pipeline/identities.py) performs this encoding.
[_complete_example()](src/rst_code_example_pipeline/extract_projects.py)
calculates `accumulated_text_hash` and `accumulated_text_hash_short` from those
same bytes. The `accumulated_text_hash` field supports internal verification of
a saved example. For a complete example, `accumulated_text_hash_short`
names its public directory within the project location. The [diagnostic
copies saved after a failure](#continuing-after-a-block-fails) have separate
directory names, even when their available inputs are identical to a
complete example's. The block's local `text_hash` and
`text_hash_short` describe only its own text.

The byte sequence starts with the version marker `rst-code-example\x00v1\x00`,
where `\x00` denotes a zero byte. The encoder sorts the JSON keys, encodes the
settings in UTF-8, and writes their byte count followed by the bytes. For each
distinct file, in relative filename order, the encoder appends the length of the
name, the name in UTF-8, the length of the contents, and the exact contents.
Every length takes eight unsigned bytes, most significant byte first, so the
reader can tell where each value ends. Names use forward slashes. The encoder
rejects absolute paths and names that escape the example directory.

[example_settings()](src/rst_code_example_pipeline/identities.py) supplies the
language, requested toolchain selections, compiler switches, classes, buttons,
splitting mode, checking flags, and generated project filenames. `main_file`
holds the name supplied by the author. `project_main_file` holds the main
program selected by extraction for a run. Classes and buttons are sorted and
deduplicated; switches and version-selection lists retain their order. The
encoding excludes the source document's path, project name, source position,
extraction-cache information, saved hashes, checking results, and logs. It
includes the requested version labels, while the [checking
fingerprint](#identifying-the-inputs-to-a-check) also identifies the executables
actually used.

For a worked example, return to `simple_decl.rst` from
[extracted files](#extracted-files). Its requested settings become the
following JSON. The line breaks and indentation here are for readability;
the encoding uses a single compact line with no spaces outside strings:

```json
{
    "buttons": ["run"],
    "classes": [],
    "compile_it": true,
    "compiler_switches": ["-gnata"],
    "gnat_version": ["default", "16.1.0-1"],
    "gnatprove_version": ["default", "16.1.0-1"],
    "gprbuild_version": ["default", "26.0.0-1"],
    "language": "ada",
    "main_file": "show_greeting.adb",
    "manual_chop": false,
    "no_check": false,
    "project_filename": "main.gpr",
    "project_main_file": "show_greeting.adb",
    "prove_it": false,
    "run_it": true,
    "spark_project_filename": null,
    "syntax_only": false
}
```

With the version selections and switches shown here, that compact JSON is
441 UTF-8 bytes. The following table shows how the complete input is
constructed. Read the rows from top to bottom, appending each row's length
prefix followed by its value. The prefixes are written in hexadecimal to
show their eight bytes; they are stored as bytes, not as hexadecimal text.
The version marker has no prefix.

| Order | Eight-byte length prefix (hex) | Value appended | Value size (bytes) |
| --- | --- | --- | --- |
| 1 | None | `rst-code-example\x00v1\x00` | 20 |
| 2 | `00000000000001b9` | The compact settings JSON shown above. | 441 |
| 3 | `000000000000000c` | The filename `greeting.ads`. | 12 |
| 4 | `0000000000000047` | The complete contents of `greeting.ads`. | 71 |
| 5 | `0000000000000008` | The filename `main.adc`. | 8 |
| 6 | `0000000000000167` | The complete contents of `main.adc`. | 359 |
| 7 | `0000000000000008` | The filename `main.gpr`. | 8 |
| 8 | `000000000000015b` | The complete contents of `main.gpr`. | 347 |
| 9 | `0000000000000011` | The filename `show_greeting.adb`. | 17 |
| 10 | `000000000000007e` | The complete contents of `show_greeting.adb`. | 126 |

For example, rows 3 and 4 append the eight-byte representation of 12, the
text `greeting.ads`, the eight-byte representation of 71, and then this
package text. Here `\n` represents one newline; the extracted file has no
newline after `end Greeting;`:

```text
package Greeting is\n   Text : constant String := "Hello";\nend Greeting;
```

The file-content rows use the exact extracted files, including whitespace
and line endings. Joining all ten rows produces
`20 + 441 + 45 + 903 + (9 * 8) = 1481` bytes: the marker, settings,
filenames, file contents, and nine length prefixes, respectively. Calculating
both accumulated hash fields from this complete sequence gives:

```text
accumulated_text_hash: 87a66df135ef12e2afddcb37d181f2fdba3e8644f6201c041df4be659c474be7f9382e73219d1e7037f7c7b82c47084c8ec2c43716f9971a3abf80baf69a737a
accumulated_text_hash_short: 627e9167b788d0aec02e1ec5fdd6eec2
```

The calculated `accumulated_text_hash_short` matches the example directory's
name. The calculated `accumulated_text_hash` matches the value saved in
`block_info.json`. Each field is calculated independently from the same
bytes. Changes to the files or requested settings can change both values
and the directory name.

The same calculation applies to the repeated clients above. Both encodings
contain the same `print_message.adb`, `main.gpr`, and `main.adc`. One contains
`message.ads` with `"First"`, while the other contains `message.ads` with
`"Second"`.
Their different `accumulated_text_hash_short` values distinguish the two
complete examples even though their displayed client code is identical.

Adding prose or inserting an unrelated block leaves a reference unchanged
when the example's files and settings stay the same. Changing an accumulated
dependency, a relative filename, or a requested operation can change the
reference.

The hash calculation leaves out the project name. Identical complete inputs
can have the same `accumulated_text_hash_short` in different projects.
Each project uses the hash as a directory name under its own path.
This field supplies a lookup reference; the
[checking cache](#reusing-a-saved-result) separately evaluates whether a
saved checking result can be reused.

The [identities.source_path()
function](src/rst_code_example_pipeline/identities.py) separately normalizes a
document's filename to an absolute path with symbolic links resolved. The
inventory uses that path to keep track of which document produced an example.
Tools use the saved line bounds to report errors and [find an extracted example
for a source line](#finding-a-record-for-a-source-location). The extractor
leaves the document path and line bounds out of `accumulated_text_hash_short`.
After an edit, extraction calculates the short hashes of the complete
examples in the current document. Cleanup compares those names with the
document's earlier paths in the inventory to decide
[which output is obsolete](#removing-obsolete-examples). Full extraction
can also inspect an earlier directory that is absent from the inventory.

#### Describing the sources available to a block

Some of an example's source files can come from earlier blocks. Extraction
must keep a record of the full source set, including the version of each
dependency, so later checking can identify all of its source inputs.

**Diagram focus:** Describe the complete source snapshot.

```mermaid
flowchart LR
    select("Select documents") --> parse("Parse blocks")
    parse --> sources("Split or reuse")
    sources --> snapshot("Write snapshots")
    snapshot --> inventory("Save inventory")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,parse,sources,inventory context
    class snapshot code
```

The [identities.source_snapshot()
function](src/rst_code_example_pipeline/identities.py) reads each distinct
source file and maps its filename to a hash of the file's contents. The
extractor saves that mapping as `CodeBlock.effective_sources`. It describes
every source file available to the example, while `CodeBlock.source_files` names
only the files introduced by that block.

For example, the last client introduces only `print_message.adb`, but it also
receives the preceding `message.ads` containing `"Second"`. Its saved
`block_info.json` includes the following fields. The angle-bracketed labels
stand for computed source digests:

```json
{
    "rst_file": "/work/course/message_versions.rst",
    "project": "Messages",
    "accumulated_text_hash": "7cb26f8c41cf7e08d2280aa750a6295a1b9b96cae7338c2299b46b692f0a6d4b36f713b0d7c698a529a557f2a588c36a1990a873e915ea04d39e4cc99c7d4ca0",
    "accumulated_text_hash_short": "2b15bdec61fb4a59827edeac72c29312",
    "source_files": ["print_message.adb"],
    "effective_sources": {
        "message.ads": "<Second declaration digest>",
        "print_message.adb": "<shared client digest>"
    }
}
```

The `accumulated_text_hash_short` field identifies the complete example within
its project. To verify the complete inputs, the pipeline calculates their hash
and compares it with the saved `accumulated_text_hash`. The individual source
digests in `effective_sources` describe the files that example can use.
Generated project and configuration files contribute to both accumulated hashes,
but are not entries in `effective_sources`. The following diagram shows how
extraction saves the accumulated pair and the source-file digests in
`block_info.json`:

```mermaid
flowchart TB
    sources["Accumulated message.ads and print_message.adb"]
    sources --> snapshot("source_snapshot()")
    sources --> encoding("example_bytes()")
    settings["Generated configuration and requested settings"] --> encoding
    hashes("_complete_example() calculates both accumulated hashes")
    encoding -->|Encoded bytes| hashes
    snapshot -->|effective_sources| record["block_info.json"]
    hashes -->|accumulated_text_hash and accumulated_text_hash_short| record
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a
    class sources,settings,record data
    class encoding,snapshot,hashes code
```

The [checking input fingerprint](#identifying-the-inputs-to-a-check) includes
these recorded source digests and the actual extracted file contents. It also
includes tools and checking options that `accumulated_text_hash_short` does
not describe. A saved `accumulated_text_hash_short` value or source-digest
mapping alone cannot establish that a checking result remains valid.

#### Rejecting duplicate examples and hash collisions

Two source blocks can attempt to use the same example directory. Saving
both there could overwrite source files or checking results belonging to
one of them. Extraction detects duplicate examples and hash collisions
before accepting the destination, so each directory continues to describe
one complete example.

**Diagram focus:** Report conflicting examples and preserve an existing
destination.

```mermaid
flowchart LR
    select("Select documents") --> parse("Parse blocks")
    parse --> sources("Split or reuse")
    sources --> snapshot("Write snapshots")
    snapshot --> inventory("Save inventory")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,parse,sources,inventory context
    class snapshot code
```

If two current blocks in a project would use the same directory, extraction
compares their [complete encoded inputs](#identifying-a-complete-example).
Matching files and settings cause a duplicate error. Different inputs
with the same `accumulated_text_hash_short` cause a hash-collision error,
which is extremely unlikely to occur accidentally. The error names the two
source locations and any conflicting existing destination stays in place.

The following table shows when extraction can reuse an existing directory,
when it uses separate directories, and when it reports a conflict.

| Situation | Result |
| --- | --- |
| Extraction runs again on a block that produces the same files and settings. | Extraction can reuse its existing directory after checking that the saved files match. |
| Two current blocks in a project produce identical complete inputs. | Extraction reports a duplicate rather than sharing a directory. |
| Identical client bodies use different accumulated dependencies. | Their complete inputs differ and ordinarily produce different `accumulated_text_hash_short` values and directories. |
| The same complete inputs occur in different project locations. | Each location can contain its own directory with that `accumulated_text_hash_short` value. |
| Different complete inputs produce the same `accumulated_text_hash_short` within a project location. | Extraction reports a collision and preserves the existing destination. |

If the catalog already has an entry for the directory, extraction uses it
to check that the saved example matches the one it has just prepared. To
detect duplicates within the document, extraction compares the complete
examples produced by the blocks in that document.

Now suppose a second chapter contains the same `Hello` block and full
extraction reaches that chapter first. The
[catalog](#tracking-sources-across-extractions) still lists `first_steps.rst`
as the source of the example directory. When both chapters are part of
the extraction, the extractor can distinguish a copy from a move by
examining what `first_steps.rst` produces now.

If `Hello` still appears in both chapters with the same project and
settings, the extractor reports a duplicate and preserves the original
files. If it cannot read the saved files to compare them, it reports the
read error and leaves the directory in place. If the author moved the
block, the catalog lets the extractor verify that the directory belonged
to `first_steps.rst`. It can then release the old record and save `Hello`
under the new chapter. The old chapter's entry stays incomplete until the
extractor finishes reading it. A targeted extraction or a refresh of just
the new chapter leaves the original record in place.

While one extractor chooses output directories and saves the catalog,
another extractor using the same build directory must wait for the
[extraction lock](#handling-extraction-failures).

#### Updating previously extracted examples

Running extraction again in the same build directory must bring previously
saved examples into agreement with the current document. The document may
have changed, or extracted files such as `message.ads` may have been edited
or removed.

Extraction keeps each client together with the package version it uses. It can
keep an intact example, write a new directory when the complete inputs change,
or rebuild the saved example when its files differ from the prepared files.
Rebuilding removes local checking files such as `block_checks.json`,
`build.log`, and `run.log`. The catalog can still [retain the result for
matching inputs](#updating-one-source-and-cleaning-older-output), but reuse also
requires any logs referenced by that result.

**Diagram focus:** Keep intact examples and rebuild those with missing or
changed files.

```mermaid
flowchart LR
    select("Select documents") --> parse("Parse blocks")
    parse --> sources("Split or reuse")
    sources --> snapshot("Write snapshots")
    snapshot --> inventory("Save inventory")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,parse,sources,inventory context
    class snapshot code
```

To determine the output for each block,
[analyze_file()](src/rst_code_example_pipeline/extract_projects.py) prepares
its complete example from the current document and uses the resulting
`accumulated_text_hash_short` value as the directory name.

These directory names identify complete inputs. An edit that changes an
example's sources or requested settings normally changes
`accumulated_text_hash_short`. Extraction writes the updated example to the
resulting new directory; [cleanup](#removing-obsolete-examples) can remove
the earlier directory once no current example needs it.

When the calculated directory already exists for the same document and
project, its saved description must agree with the prepared example:

- The saved `accumulated_text_hash` must equal the value calculated for the
  prepared example.
- The saved requested settings must match the prepared example's settings.
- The catalog's `files` mapping, when available, must match the filenames
  and hashes of the prepared files.

If a comparison fails, the saved description and the prepared example
disagree even though they claim the same directory name. Extraction
reports a [hash collision](#rejecting-duplicate-examples-and-hash-collisions)
and preserves the directory. Accidental collisions between different complete
inputs are extremely unlikely. An inconsistent saved description can also
trigger this error.

After accepting an existing directory, extraction checks its saved source
description and actual source and configuration files. If they match the
prepared example and there are no unexpected source or project files, it
keeps the local checking files and logs. Otherwise, rebuilding removes
those files from the directory. In both cases, it saves the current block
description in `block_info.json`.

During subsequent checking, the [checking cache](#reusing-a-saved-result)
validates any retained result against the current checking inputs before
reusing it.

For example, use the four-block version of `message_versions.rst`, first
introduced in [Using a declaration from an earlier
block](#using-a-declaration-from-an-earlier-block) and extended in [Repeating a
client after changing the
package](#repeating-a-client-after-changing-the-package). Replace `"First"` with
`"Updated"` in its first package declaration:

```rst
.. code:: ada compile_button project=Messages

    package Message is
       Text : constant String := "Updated";
    end Message;
```

Keep the other three blocks as they were and extract the whole document
again into the same `test_output` directory. The first client (second code
block) now needs `message.ads` containing `"Updated"`. Its own text has not
changed, but its
`accumulated_text_hash_short` changes because the dependency changed.
Extraction writes the new example under that new value and removes the
earlier path if no current block in this document and project produces the
earlier value. After a successful check, the new client's `run.log` contains
`Updated`. The last client (fourth code block) still receives `"Second"` and
keeps its existing reference.

An example directory can need repair even when the document still
produces the same `accumulated_text_hash_short`. Extraction rebuilds the
directory if a prepared file is missing or different, or if it finds an
extra `.adb`, `.ads`, `.c`, `.h`, `.gpr`, or `.adc` file. A `run.log`
or a compiler object file on its own does not trigger a rebuild.
Rebuilding removes the local result file and logs. A matching result
can [remain in the catalog](#updating-one-source-and-cleaning-older-output).

| Retained output before extraction | What extraction does |
| --- | --- |
| The saved description and actual files match the prepared example. | It keeps the files and checking results, and updates the block description. Checking then decides whether the saved result still applies. |
| The earlier package declaration changed in the document. | It writes the client and the updated package declaration to a new directory. The old directory becomes a candidate for cleanup if no current block in that document and project needs it. |
| `message.ads` is missing or was edited in the extracted directory. | It restores the files at the current example path and removes the local result file and logs. |
| An unrelated `unexpected.adb` was added to the extracted directory. | It rebuilds that directory from the prepared example and removes the local result file and logs. |

The following decision diagram shows how extraction chooses whether to keep
or replace an example's files before the checking cache evaluates result reuse.
The orange diamonds represent decisions, and their outgoing arrows are
labeled with the answers:

```mermaid
flowchart TB
    prepared["Complete files and settings from the document"]
    hashes("Calculate accumulated hashes<br/>and choose the example directory")
    prepared --> hashes
    hashes --> exists{"Destination exists?"}
    exists -->|No| install("Write prepared files")
    full{"Saved description and digests match the prepared example?"}
    exists -->|Yes| full
    full -->|No| conflict("Report conflict and preserve destination")
    compare{"Actual files match, with no unexpected source or project files?"}
    full -->|Yes| compare
    compare -->|Yes| keep("Keep existing files and logs")
    compare -->|No| rebuild("Replace directory with prepared files")
    install --> write("Write current block information")
    keep --> write
    rebuild --> write
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a
    class prepared data
    class hashes,exists,full,conflict,compare,keep,rebuild,install,write code
```

The diagram covers new destinations and existing directories with readable
metadata. If a symbolic-link destination leads to metadata for another
document or project, extraction preserves the link. Extraction also
preserves the link if the saved description establishes a conflict with
the prepared inputs. When it accepts the destination for writing,
extraction removes the link itself and writes a real directory at that
path. The link's target remains untouched.

If `block_info.json` is missing, extraction checks ownership and the
expected example against any catalog record for that path. A record for
another document, or a record that disagrees with the complete prepared
inputs, protects the directory from replacement. If extraction accepts the
destination, it reports the missing description and rebuilds the directory
even if its source files and `main.gpr` are intact.

#### Saving cached source contents

Extraction saves fresh splitting results after the source files and any
requested example files have been written successfully. For an active block,
extraction first writes its sources, generated project files, and
`block_info.json`. When that work returns successfully,
[_source_transaction()](src/rst_code_example_pipeline/extract_projects.py)
calls [SourceCache.publish()](src/rst_code_example_pipeline/extraction_cache.py)
before cleaning up its temporary directory.

In [targeted extraction](#targeted-extraction), the temporary pass works
out which complete examples the project still needs and can read cache
entries. The later pass that writes the selected client can save a cache
entry for the package declaration it depends on, even though the
declaration is inactive and this run writes no example directory for it.

New cache data is written through a temporary file that replaces the file
for that key. The write is skipped for reused source contents or an
unavailable cache key. Handled write and validation errors are reported as
warnings and do not reject the extracted example.
Saving the cache file happens before saving the final checking selection;
a later failure does not undo a cache file already written.

#### Block failures during extraction

A block fails when an error prevents the extractor from preparing or
saving that block's example. The parser can read a block successfully
even when extraction later rejects one of its declarations.

##### A required button option is missing

The middle block of the [Recovery example](#handling-extraction-failures)
declares project `Recovery` and the Ada package `Message`. Its directive
omits the required button option.

```rst
.. code:: ada project=Recovery

    package Message is
       Text : constant String := "Rejected";
    end Message;
```

The parser reads the package text. The extractor reports the missing
button option before it splits the block or changes `message.ads`.
The `no_button` option supplies the required declaration for this block
when no build, run, or proof is requested.

##### Splitting produces no source files

For C blocks, a filename marker such as `!hello.c` tells the extractor
where to put the lines that follow it. The block below contains a C
function and omits the marker.

```rst
.. code:: c compile_button project=Return_Zero

    int main(void) {
        return 0;
    }

The program returns zero.
```

The splitter produces no files, so extraction reports
`Failed to chop example, skipping`. It cannot build an example directory
for this block. Adding `!hello.c` before the function gives the splitter
a filename for those lines.

##### Two blocks produce the same example

In the [repeated-client
example](#repeating-a-client-after-changing-the-package), removing the
second package declaration leaves both clients using
`message.ads` with `"First"`. Their files and settings match, so both clients
would use the same directory. Extraction saves the first client and
reports a duplicate for the second. The first client's directory stays
associated with the first block.

##### Writing the block description fails

Suppose extraction has prepared the source files, accepted the
destination, and copied the files there. If writing `block_info.json`
then raises a filesystem error, extraction reports a failure for that
block. Checking would still need the missing description to know which
checks the declaration requested. The extractor leaves the block out of
the current records and attempts to remove the partial directory. The
[Recovery example](#handling-extraction-failures) also follows the effect
of this failure on the sources available to later blocks.

When the cache has no usable entry, the extractor splits the block.
If the split and the remaining work succeed, extraction saves the
example normally.

During full extraction, `extract-code` reports a block failure at the
block's source location and leaves that block out of the examples saved
in the run. A missing project name stops extraction before it prepares
individual blocks. Build and program outcomes come later, during
[checking](#checking).

#### Continuing after a block fails

Full extraction continues after a block fails so one run can reveal errors
in several blocks. Later blocks in the same project use the files that
extraction could collect. These blocks have a source accumulation error
because their inputs exclude the changes from an earlier failed block.
Earlier blocks and other projects in the document keep their own outcomes.

**Diagram focus:** Recover accumulated sources before continuing a full
extraction.

```mermaid
flowchart LR
    select("Select documents") --> parse("Parse blocks")
    parse --> sources("Split or reuse")
    sources --> snapshot("Write snapshots")
    snapshot --> inventory("Save inventory")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,parse,inventory context
    class sources,snapshot code
```

After a failure, [analyze_file()](
src/rst_code_example_pipeline/extract_projects.py) attempts to restore the
project's sources to their state before the failed block. That block
produces no saved record for checking. For each later block in the same
project and document, extraction reports where earlier blocks failed and
tries to prepare the later block's files. It reports any new error at
that block's location. When preparation and saving succeed, the later
block's `block_info.json` keeps a record of the preceding failures in
`accumulation_failures`.

Each failure is a dictionary with three keys.

- `line` points to the failed block in the version of the document that
  extraction read.
- `text_hash` identifies the failed block's own code body, which can help
  recognize it after it moves. The value is `null` when unavailable.
- `message` explains what went wrong during extraction.

For example, if blocks at lines 9 and 33 fail in the same project, a
client at line 18 records the failure at line 9. A client at line 39
records both failures in document order. The checking command reports the
saved failures for each client alongside any errors it finds in that
client's requested checks.

For example, suppose extraction of the second package declaration fails in
the [four-block `message_versions.rst` example](
#repeating-a-client-after-changing-the-package). The final client receives
`message.ads` containing `"First"`. Its files and settings now match the
first client's, so the extractor saves the final client in a separate
directory whose name starts with `incomplete-`. The suffix is derived
from the later block's document path, its line, and its
`accumulated_text_hash_short`. The first client's directory stays
available under its original reference. Checking can still build and
run the final client and reports a failure even if it
prints `First` successfully. The [Recovery example](
#handling-extraction-failures) shows the commands and the saved outcome
for a similar case.

The extractor removes a failed block's partially written example directory if it
had accepted that destination for writing. After a full extraction,
[cleanup](#removing-obsolete-examples) looks for earlier example directories
that this run no longer produces. It preserves destinations protected by a
duplicate or collision error.

Targeted extraction first prepares every block in the selected project
using temporary files. If preparation fails, extraction stops updating that
project before changing any of its saved examples. See
[targeted extraction](#targeted-extraction) for when this pass runs and
[extraction failures](#handling-extraction-failures) for the effects of a
failure during recovery.

### Handling extraction failures

After [an error in one block](#block-failures-during-extraction), earlier
completed examples stay on disk. Extraction can also fail when saving
the document's inventory entry or the selection file. The recovery steps
depend on which operation failed and whether the extractor had already
changed the project's accumulated sources.

**Diagram focus:** Recover sources and keep an accurate record of completed
output.

```mermaid
flowchart LR
    select("Select documents") --> parse("Parse blocks")
    parse --> sources("Split or reuse")
    sources --> snapshot("Write snapshots")
    snapshot --> inventory("Save inventory")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,parse context
    class sources,snapshot,inventory code
```

After a block fails, extraction attempts to restore the project's `latest`
directory so later blocks can use the earlier declarations. It also removes a
partial example directory if it had accepted that destination for writing, and
checks which directories from earlier runs the document still needs. A directory
protected after a [duplicate or collision
error](#rejecting-duplicate-examples-and-hash-collisions) stays in place.

[analyze_file()](src/rst_code_example_pipeline/extract_projects.py) uses
[execution.extract_build()](src/rst_code_example_pipeline/execution.py) to lock
the build directory while it loads the inventory, prepares and writes examples,
and saves the catalog and selection. The lock is stored in the build root's
`.rst_pipeline/extract.lock`. It uses an exclusive local
[flock](https://docs.python.org/3/library/fcntl.html#fcntl.flock) without an
overall wait deadline. Concurrent extraction calls for that build root wait for
one another before reading the inventory or claiming destinations. The state
directory and lock file must not be symbolic links, and the lock must be a
regular file. The helper closes its file descriptors on exit but retains the
lock file; do not unlink it while extraction processes might use it. This lock
does not coordinate with the per-example [checking
lock](#serializing-checks-of-one-example), and it provides no filesystem
rollback after a process dies.

A multi-document incremental invocation holds `extract.lock` once per
document extracted. Its operations run in this order.

1. `incremental.select()` reads the earlier inventory to select work
   before any call acquires `extract.lock`.
2. The command cleans up output for deleted documents. Inventory writes
   can take the [catalog writer lock](#recovering-catalog-storage-and-exports).
3. Each call to `analyze_file()` acquires `extract.lock` before loading
   that document's current inventory and releases it on exit. Another
   invocation can run its own selection or cleanup while a document is
   being extracted, or acquire the lock between document updates.

Before changing sources,
[analyze_file()](src/rst_code_example_pipeline/extract_projects.py) validates
the block's declarations. It requires a button indicator unless a [no-check or
syntax-only declaration](#code-block-declarations) exempts the block. A
[no_button indicator](src/rst_code_example_pipeline/blocks.py) explicitly
requests none of the build, run, or proof actions. Proof requires Ada unless one
of those same exemptions applies. Exempt blocks still need successful source
extraction.

The example below uses `recovery_example.rst` to show how checking can
still run a client after extraction misses a change to its dependencies.
The middle block deliberately omits the required button indicator.

```rst
Continue after an invalid declaration
=====================================

.. code:: ada no_button project=Recovery

    package Message is
       Text : constant String := "Kept";
    end Message;

The next block is invalid because it has no button indicator.

.. code:: ada project=Recovery

    package Message is
       Text : constant String := "Rejected";
    end Message;

The final client needs the package declaration from the preceding block.

.. code:: ada run_button project=Recovery main=print_message.adb

    with Ada.Text_IO;
    with Message;

    procedure Print_Message is
    begin
       Ada.Text_IO.Put_Line (Message.Text);
    end Print_Message;

The value printed by the client depends on which declaration is available.
```

The extraction command runs from the document's directory.

```sh
extract-code --build-dir test_output recovery_example.rst
```

The command reports the missing button indicator for the middle block and
the source accumulation error for the final client. It exits with status `1`.
It saves the first declaration and a copy of the final client for checking.
The client's `message.ads` still contains `Kept`. Immediately after
extraction, these files are present in the project directory.

```text
test_output/projects/Recovery/
|-- latest/
|   |-- message.ads
|   `-- print_message.adb
|-- <first-declaration-directory>/
|   |-- message.ads
|   `-- block_info.json
`-- incomplete-<directory-suffix>/
    |-- message.ads
    |-- print_message.adb
    |-- main.gpr
    |-- main.adc
    `-- block_info.json
```

The directory labels stand for the emitted names. All three copies of
`message.ads` contain the first declaration.

```ada
package Message is
   Text : constant String := "Kept";
end Message;
```

The final client's `block_info.json` contains this dictionary in its
`accumulation_failures` list. The `text_hash` identifies the package
declaration containing `"Rejected"`.

```json
{
  "line": 12,
  "text_hash": "78f243485ef97322bf835cb6fbe30f597c211b193955c7034928af0b779e80a5a852b50a55e6c11afe37f9bb4ff91e2fbd3ac56351c1281d17a9bf2163114079",
  "message": "Expected at least 'no_button' indicator, got none!"
}
```

The checking command can run separately after extraction reports the failure.

```sh
check-code --build-dir test_output
```

The client's `run.log` contains `Kept`. Its `block_checks.json` records that
the `RUN` phase succeeded, the `ACCUMULATION` phase failed, and the overall
`status_ok` is `false`. `check-code` reports the earlier failure's location
and missing button indicator from `block_info.json` and exits with
status `1`. If the client also contains a misspelled name, checking
reports the compiler diagnostic as well.

The inventory entry is incomplete because the middle block failed during
declaration validation. The diagram shows how extraction records that
failure and how it affects the checking result for the final client.

```mermaid
flowchart TB
    first["First declaration"] --> sources["message.ads: Kept"]
    invalid["Missing button indicator"] --> error("Report declaration failure")
    sources --> client["Final client with Kept"]
    error --> client
    client --> mark("Save sources and earlier failure")
    mark --> outcome("Extraction exits with status 1")
    mark --> check("Checking reports the earlier failure")
    check --> result["RUN passes, overall result fails"]
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a
    class first,sources,invalid,client,result data
    class error,mark,outcome,check code
```

Failures during source preparation or example writing need additional
recovery, described below. The declaration example does not exercise those
later restoration steps.

The [_source_transaction()
helper](src/rst_code_example_pipeline/extract_projects.py) is a [context
manager](
https://docs.python.org/3/library/contextlib.html#contextlib.contextmanager).
Its caller uses a with statement: the helper prepares sources before the body
runs and handles recovery if the body raises an error. It backs up the project's
accumulated `latest` directory and prepares a temporary copy with the block's
source changes. The helper obtains this block's source contents from the
extraction cache or by splitting again. The result must contain at least one
file, and each output filename must contain no directory components. After
writing and hashing those files, the helper installs the prepared tree as
`latest`. While that tree is installed,
[_complete_example()](src/rst_code_example_pipeline/extract_projects.py) copies
the accumulated sources into a temporary candidate directory, generates the
requested project files, and calculates `accumulated_text_hash` and
`accumulated_text_hash_short`.

[_analyze_file()](src/rst_code_example_pipeline/extract_projects.py)
validates the destination and writes the active example and its description.
After writing the example files and `block_info.json` and completing
source preparation, it keeps the new source filenames and adds the example
to the list of records for the document. The inventory update comes later.

Preparation failures leave the preceding `latest` tree untouched. If
installation or the with statement's body fails, `_source_transaction()`
attempts to restore the preceding tree and re-raises the error. If no preceding
tree existed, recovery removes the new tree instead. This helper restores only
`latest`, not an older example directory. Its caller separately removes partial
output for a destination it had accepted for writing. Cleanup compares
earlier directory names with the paths saved for the current examples to
decide [which directories it can remove](#removing-obsolete-examples).
Cleanup preserves a destination protected after a duplicate or collision
error, including after full extraction.

Earlier completed examples remain saved when a later block or the final
selection write fails. A restoration error can leave `latest` only
partly restored. Removing a temporary working directory after installation
can also fail after the new `latest` is already in place.

During compiler-based extraction, `_source_transaction()` closes its
temporary tool environment after it obtains the source contents.
The per-block handler reports an exception removing those links or
temporary directories as a block failure. If source restoration raises
another error, that error can replace the original one. Errors outside the
per-block handler, such as a failure restoring the caller's working
directory, can propagate from `analyze_file()`.

Consider the same `Recovery` document with `no_button` added to the middle
block. Suppose extraction installs the `"Rejected"` version of `message.ads` in
`latest` and then fails while writing that block's `block_info.json`. If
recovery succeeds, it restores the `"Kept"` version of `message.ads` in `latest`
and removes the partial example directory. Extraction can then save the final
client with the restored `message.ads` and the accumulation error. When
checked, the client prints `Kept` and its overall result is a failure.

Targeted extraction adds a preparation step before resetting the project's
`latest` directory in the build tree or writing selected examples. It prepares
every block in the selected project using temporary files and copied block
descriptions. If preparation fails, the project's existing examples stay in
place and extraction reports failure. If preparation succeeds but writing the
selected example fails, the extractor attempts to restore the earlier sources
and remove any partial output it accepted for writing.

For example, after a new invalid declaration prevents preparation for
the last client in `message_versions.rst`, its old directory stays on
disk. Since the document changed and the extractor could not verify the
current example, the old path is kept for cleanup in `retained_records`.
`check-code` does not select it as current. If the document bytes are
unchanged and the saved metadata still matches, the inventory can keep
the protected record current. See
[Updating one source and cleaning older
output](#updating-one-source-and-cleaning-older-output).

The [extract-code command](#extracted-files) reports a document failure
and continues to later documents when it receives a failure flag or
catches [OSError](https://docs.python.org/3/library/exceptions.html#OSError),
[ValueError](https://docs.python.org/3/library/exceptions.html#ValueError), or
[TypeError](https://docs.python.org/3/library/exceptions.html#TypeError).
Any such failure gives the command exit status `1`. A run without
extraction errors exits with status `0`.

If initializing the selection file raises one of those errors, the command
also exits with status `1` after continuing extraction without writing a
new selection. An older selection may still exist and can be read by
`check-code` if it passes validation. Its contents cannot be assumed to
describe this extraction. See
[Selecting records for checking](#selecting-records-for-checking) for the
checks performed on a named file.

A missing project name raises
[SystemExit](https://docs.python.org/3/library/exceptions.html#SystemExit)
and stops immediately. Other unhandled errors, including build-root setup
failures, can also stop the run.

Use the following cases to determine what checking can select after a full
extraction fails. The [inventory update and invalidation
rules](#updating-one-source-and-cleaning-older-output) explain when earlier
records are cleared.

| Failure | Later blocks in the document | Later documents | What checking can select from this document |
| --- | --- | --- | --- |
| A [block fails](#block-failures-during-extraction) and extraction recovers successfully. | Extraction continues. It reports preceding failures for later blocks in the same project. | Extraction continues. | Current records, including later blocks saved for diagnostic checks. |
| An error escapes document processing. | Extraction stops processing that document. | Extraction continues if the command handles the exception. | No current examples from the document if invalidation succeeds. |
| A selected block has no project name. | Extraction stops with `SystemExit`. | The command exits. | No current examples from the document if invalidation succeeds. |

### Removing obsolete examples

Editing or deleting a block can leave an earlier example directory in the
build tree. Extraction must identify output that the current document no
longer produces while preserving directories still needed by current
examples. Cleanup compares earlier paths with the paths saved by the
current extraction.

**Diagram focus:** Compare earlier paths with the examples still present.

```mermaid
flowchart LR
    select("Select documents") --> parse("Parse blocks")
    parse --> sources("Split or reuse")
    sources --> snapshot("Write snapshots")
    snapshot --> inventory("Save inventory")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,parse,sources context
    class snapshot,inventory code
```

For complete examples, the path within a project is named by
`accumulated_text_hash_short`. When no current block produces an earlier
path, cleanup can remove its directory after it verifies which document
and project produced the saved output. The same comparison covers the
`incomplete-` paths saved for diagnostic checking. After a successful
full extraction, their old directories are candidates for removal.

For example, remove the last client from `message_versions.rst` and extract
again. Its `2b15bdec61fb4a59827edeac72c29312` directory is obsolete. If instead
another current block produces that same complete example, the
`accumulated_text_hash_short` remains current even if the block's source
lines have moved.

#### Full extraction

A **full extraction** processes the whole document and saves the examples
that were extracted successfully. Cleanup compares the earlier directories
for that document with the examples produced by this run. An earlier
directory is a candidate for removal when no current example needs it.

The inventory keeps a record of which document produced each example
directory. This also lets cleanup find earlier output when a project has
been renamed or removed, or when the document no longer contains any
supported code blocks.

After the last `Hello` example is removed, a copy of `hello.adb` may
still be in `projects/Hello/latest/`. Before removing that directory,
cleanup compares its filenames and contents with the sources saved for
the removed example.
If they match, it can remove that directory too. An edited `hello.adb`,
a symlink, or an extra directory such as `notes/` is reason to preserve
it. Cleanup also leaves `latest/` in place if another example still uses
the project or if the project contains an entry it cannot identify.

#### Targeted extraction

A **targeted extraction** can write new source and project files for the
selected example. Other current blocks can still need their existing
directories. Before writing the selected example, the extractor works
out which directory each block in the project needs.

To do this,
[_current_examples()](src/rst_code_example_pipeline/extract_projects.py)
assembles each block's complete sources and configuration in temporary files,
including blocks before and after the selected one. It uses copies of the parsed
blocks to calculate their `accumulated_text_hash_short` values. Each value names
a directory that the current document needs under that project.

For example, start with the original four-block `message_versions.rst`
document and its already extracted examples. Select only the second code
block for extraction. All four examples are still in the document, so all
four directories below are still needed. Their parent directory is
`test_output/projects/Messages/`:

| Code block | Directory still needed | Source and project files selected for writing? |
| --- | --- | --- |
| First: package containing `"First"`. | `4f1933d7b96ca89439723e97e9bd9bd3/` | No. |
| Second: first client. | `ce061aa62ba892cd0d1c77d58f09c307/` | Yes. |
| Third: package containing `"Second"`. | `624788d172409344496bf89277a60f63/` | No. |
| Fourth: last client. | `2b15bdec61fb4a59827edeac72c29312/` | No. |

The fourth code block's directory is kept even though that block was not
selected. If you instead remove that block from the document and target
only the second code block, preparation no longer produces
`2b15bdec61fb4a59827edeac72c29312`. Its earlier directory then becomes a
candidate for removal, just as it does during full extraction.

The extractor gives the inventory the expected `block_info.json` path
for each block. Those paths protect any matching directories from cleanup.
The inventory's current records describe examples actually written or
verified on disk. A calculated path alone does not establish a current
record.

To target the first client, count lines from 1 at the start of the ReST
document. Pass `--code-block-at` a line in the block's body. In the
four-block document, `with Ada.Text_IO;` in the first client is on line 14.
That same line has index 13 for
[source-location lookup](#finding-a-record-for-a-source-location).

```sh
extract-code --build-dir test_output --code-block-at 14 \
  --extracted_projects test_output/selected.json message_versions.rst
```

Only that client appears in the new selection. See
[Selecting records for checking](#selecting-records-for-checking) for how
to pass the file to `check-code`.

An unselected example can still receive a new `block_info.json`.
For example, inserting three lines of prose before the first block and
targeting the second moves the saved line bounds for the first block.
[_refresh_unselected()](src/rst_code_example_pipeline/extract_projects.py)
updates those bounds when the existing source and configuration files match
the current complete example. Its files and logs stay in place, and the
catalog can retain a compatible checking result. The selected block is
the only one for which this run can create or repair the example files.

The temporary preparation may reuse [saved splitting
results](#reusing-source-extraction), but it saves neither new example
directories nor new cache entries. If a block cannot be prepared, or the project
contains a duplicate or collision, the project's update stops before its
existing example files are changed.

For example, start with all four original directories, replace `"First"`
with `"Updated"`, and target the last client. Under the settings shown here,
the first client now needs
`test_output/projects/Messages/d1b8374871120e6275c02e18d0084a5e/`,
which does not exist in this build. The extractor calculates that name
during preparation. It removes the previous first-client directory if
cleanup verifies it, and it can write new files only for the selected
block. The first client's replacement therefore appears in neither the
current inventory records nor the
[selection file](#selecting-records-for-checking). The selection lists the
last client alone.

If the third block's saved directory is intact, extraction verifies it
and keeps its saved `active` flag. It was `true` after the original full
extraction, so a later `check-code` run without a selection file also
checks that package. Its existing record stays current even though the
new selection names only the last client.

Projects outside the selection keep their earlier output while they remain
in the document. If a project has disappeared from the document entirely,
the inventory can still identify its earlier output for cleanup.

#### Checks before deleting a directory

Before removing an obsolete directory, cleanup checks which document and
project produced it. This prevents one document's update from deleting
another document's examples.

Start with the [four blocks in
`message_versions.rst`](#repeating-a-client-after-changing-the-package) and
their extracted directories. Remove the last client (the fourth code block) and
run full extraction again. The document no longer needs
`test_output/projects/Messages/2b15bdec61fb4a59827edeac72c29312/`, so that
directory is a candidate for deletion.

If the inventory still lists the directory, cleanup compares its earlier
entry with `block_info.json` inside the directory. Both descriptions must
identify the same `message_versions.rst` file and the project `Messages`.
They must also agree on both hashes for the last client.

```text
accumulated_text_hash: 7cb26f8c41cf7e08d2280aa750a6295a1b9b96cae7338c2299b46b692f0a6d4b36f713b0d7c698a529a557f2a588c36a1990a873e915ea04d39e4cc99c7d4ca0
accumulated_text_hash_short: 2b15bdec61fb4a59827edeac72c29312
```

Matching descriptions identify the directory as the last client's obsolete
output. Cleanup can remove it even if `message.ads` was changed from
`"Second"` to `"Updated"` or is missing.

Now suppose cleanup has already removed the last client's directory and its
inventory entry. Someone restores the directory from a backup. On the next
full extraction, cleanup finds the last client's directory at its old path,
with no inventory entry for it.

Cleanup checks that the restored `block_info.json` names
`message_versions.rst` and project `Messages`, and that
`accumulated_text_hash_short` matches the directory name.

The last client's `block_info.json` lists `message.ads` and
`print_message.adb` under `effective_sources`, as shown in the
[earlier JSON example](#repeating-a-client-after-changing-the-package).
Cleanup uses those names to read the two source files. It recalculates
`accumulated_text_hash` from their actual bytes, the restored project and
configuration files, and the saved settings. Cleanup removes the directory
when this hash matches the one saved in `block_info.json`.

The backup may be incomplete. For example, someone might accidentally
delete the extracted copy of `message.ads` before making the backup. The
restored directory would then be missing `message.ads`, while
`block_info.json` would still list it under `effective_sources`.

Assume the other restored files and settings are unchanged. The table shows
how the copy of `message.ads` in the backup affects what cleanup does to the
last client's restored directory.

| `message.ads` in the backup | What cleanup does to the restored directory |
| --- | --- |
| Contains the original value `"Second"`. | The recalculated hash matches the saved hash, so cleanup removes the directory. |
| Contains `"Updated"`. | The recalculated hash differs from the saved hash. Cleanup warns about the mismatch and keeps the directory. |
| The file is missing from the backup. | Cleanup needs the bytes of `message.ads` to recalculate the hash. It warns that the file is missing and keeps the directory. |

Each warning names the directory the project cleanup pass skipped and
explains why. Extraction continues with the other directories.

If the inventory still lists the obsolete directory and `block_info.json`
is missing, inventory cleanup fails with an error and keeps the directory.
It needs the saved description to verify that the directory belongs to
this document and example. In the backup case above, there is no inventory
entry for the restored directory, so the project scan can warn and leave
it in place when the source bytes are missing.

Directories protected after a duplicate or collision error are preserved.
The [inventory cleanup rules](#updating-one-source-and-cleaning-older-output)
describe the remaining validation and failure behavior. Throughout these
comparisons, a block's line number is only a diagnostic location; cleanup
uses the example directories and their saved descriptions to decide what
can be removed.

#### Removing output for deleted documents

An incremental run can find that an earlier document has been deleted.
Cleanup uses its inventory entry to find example directories that still
belong to it.

`remove_source()` uses current and retained records. If neither an entry for the
source nor a catalog exists, it can discover readable saved metadata for that
source. Its [_prune_records()
helper](src/rst_code_example_pipeline/inventory.py) requires the saved source,
project, and both accumulated digests to match the earlier record before
removing a directory. Diagnostic line bounds do not determine removal. The
helper preserves directories whose metadata identifies a different source,
project, or accumulated digest. The comparison with a recorded
`accumulated_text_hash` establishes which complete example the metadata
describes; it does not reread obsolete source files. An obsolete directory can
be removed even if a source file was edited or deleted, provided the description
still confirms its ownership.

If `_prune_records()` succeeds, `remove_source()` saves the catalog without the
source entry. If cleanup deletes one directory and then raises `OSError`,
`ValueError`, or `TypeError` on a second directory, `remove_source()` attempts
to mark the document incomplete and re-raises the cleanup error. If invalidation
succeeds, checking can no longer select the remaining example as current, and a
later cleanup can find it through `retained_records`. The first directory stays
deleted. If invalidation itself fails, that error can propagate instead. See
[Updating one source and cleaning older
output](#updating-one-source-and-cleaning-older-output).

### Tracking sources across extractions

The [extracted files](#extracted-files) describe individual examples. A later
extraction also needs to know which documents were processed and which output
came from each document. The
[inventory](src/rst_code_example_pipeline/inventory.py) keeps that information
across runs. For each source document, it keeps a record of the document's
[content digest](#information-recorded-for-each-document), the examples
extracted from it, and whether extraction covered the whole document
successfully. It also remembers earlier output that may need removal.

**Diagram focus:** Keep the document inventory and reconcile earlier output.

```mermaid
flowchart LR
    select("Select documents") --> parse("Parse blocks")
    parse --> sources("Split or reuse")
    sources --> snapshot("Write snapshots")
    snapshot --> inventory("Save inventory")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,parse,sources,snapshot context
    class inventory code
```

For example, create a document named `greetings.rst` with two independent
projects, `Greeting_Hello` and `Goodbye`. Each uses a
[run_button declaration](#code-block-declarations) to request building and
running its program:

```rst
Greeting examples
=================

.. code:: ada run_button project=Greeting_Hello main=hello.adb

    with Ada.Text_IO;

    procedure Hello is
    begin
       Ada.Text_IO.Put_Line ("Hello");
    end Hello;

.. code:: ada run_button project=Goodbye main=goodbye.adb

    with Ada.Text_IO;

    procedure Goodbye is
    begin
       Ada.Text_IO.Put_Line ("Goodbye");
    end Goodbye;
```

From the directory containing `greetings.rst`, extract both examples into
the same [build directory](#extracted-files):

```sh
extract-code --build-dir test_output greetings.rst
```

Extraction writes the examples below `test_output/projects/Greeting_Hello/` and
`test_output/projects/Goodbye/`. The inventory keeps a record of `greetings.rst`
as the source of both examples. The distinct project name lets this `Hello`
program coexist with the one from `first_steps.rst`. See [Rejecting duplicate
examples and hash collisions](#rejecting-duplicate-examples-and-hash-collisions)
for examples that use the same project and directory.

Now remove the `Greeting_Hello` project from the document, leaving this content:

```rst
Greeting examples
=================

.. code:: ada run_button project=Goodbye main=goodbye.adb

    with Ada.Text_IO;

    procedure Goodbye is
    begin
       Ada.Text_IO.Put_Line ("Goodbye");
    end Goodbye;
```

Extract the whole document again into the existing build directory:

```sh
extract-code --build-dir test_output greetings.rst
```

The inventory now keeps a record of only the `Goodbye` example for
`greetings.rst`. Looking only at project names still present in the document
would not find the older `Greeting_Hello` output. The inventory remembers which
output came from `greetings.rst`, so the extractor can identify and remove the
obsolete `Greeting_Hello` example directory while keeping the current `Goodbye`
example. It checks the saved block information before removing a directory,
preserving output that now belongs to another document or example. The [cleanup
rules](#updating-one-source-and-cleaning-older-output) explain those comparisons
and what happens if cleanup fails.

Completeness matters even when extraction produces no examples. For example,
create `chapter_notes.rst` with only ordinary prose:

```rst
Notes for the reader
====================

This chapter introduces the subject in words.
Its runnable examples will be added later.
```

From the directory containing that document, run a full extraction:

```sh
extract-code --build-dir test_output chapter_notes.rst
```

The command succeeds without producing an example directory for this
document. The tree shows the state files it uses. The `Goodbye` example
from the preceding walkthrough can still be present under `projects/`.

```text
test_output/
`-- .rst_pipeline/
    |-- extract.lock
    |-- catalog.sqlite3
    `-- inventory.json
```

The inventory entry for `chapter_notes.rst` keeps the document's content
digest, sets `complete` to `True`, and lists no examples. The catalog
includes this entry when it writes `inventory.json`. You can inspect
the completeness flag and count the records through the
[Catalog API](src/rst_code_example_pipeline/catalog.py).

```sh
python3 - <<'PYTHON'
from pathlib import Path
from rst_code_example_pipeline.catalog import Catalog

sources, _ = Catalog("test_output").sources()
entry = sources[str(Path("chapter_notes.rst").resolve())]
print("complete:", entry["complete"])
print("example records:", len(entry["records"]))
PYTHON
```

The output is:

```text
complete: True
example records: 0
```

Before this first extraction, the new build directory has no entry for
`chapter_notes.rst`. Finding no extracted examples at that point does not
tell the pipeline whether the document has no supported code blocks or has
simply never been processed. After the command succeeds, the complete entry
establishes that extraction processed the whole saved version of the document
and found no supported code blocks.

An incomplete entry gives different information. The
[failed-block example](#handling-extraction-failures) saves two records.
The first is the package declaration. The second is the client saved for
diagnostic checks. The middle block failed, so the inventory entry has
`complete` set to `False`. A targeted
run also leaves an incomplete entry: successfully extracting a selected block
does not establish that the whole document was extracted.

[Incremental extraction](#selecting-documents-for-incremental-extraction)
uses these distinctions when deciding which documents need processing:

| Saved state for a document | What is known | What an incremental run does |
| --- | --- | --- |
| Complete entry with no example records | The entire saved document was processed successfully and had no supported code blocks. | It can retain this entry when the document bytes and extraction inputs still match. |
| No entry | There is no saved baseline for the document. | It processes the whole document to establish a baseline. |
| Incomplete entry | A successful full extraction has not been established, even if some valid examples were saved. | It processes the whole document again. |

These decisions apply to present documents discovered within the run's selected
scope. An explicit change request can also force a refresh of a complete
entry. Completeness describes extraction; it does not establish that any
requested compilation, execution, or proof checks passed.

The [Inventory class](src/rst_code_example_pipeline/inventory.py) loads and
updates these source descriptions for one build directory. Its `sources`
mapping is an in-memory copy: changing it alone does not save anything.
Methods such as [replace_source()](src/rst_code_example_pipeline/inventory.py)
and [save()](src/rst_code_example_pipeline/inventory.py) save updates through
the [Catalog class](#storing-the-inventory-and-checking-results-in-the-catalog),
which manages the database. Inventory also prepares source descriptions for a
[selection](#selecting-records-for-checking). A selection identifies the records
intended for checking by one invocation; the inventory retains information
about all documents tracked in the build directory. Replacing a selection
does not discard the other documents' inventory entries. To inspect them,
read the [inventory JSON export](#information-recorded-for-each-document) or
call [Catalog.sources()](src/rst_code_example_pipeline/catalog.py), which
returns the source entries and their generation numbers.

#### Information recorded for each document

A document's inventory entry connects its original contents with the
examples extracted from it. Later runs use this information to recognize
unchanged input, distinguish complete and incomplete extractions, and find
earlier output that may need removal.

**Diagram focus:** Describe the document and its completed extraction output.

```mermaid
flowchart LR
    select("Select documents") --> parse("Parse blocks")
    parse --> sources("Split or reuse")
    sources --> snapshot("Write snapshots")
    snapshot --> inventory("Save inventory")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,parse,sources,snapshot context
    class inventory code
```

The `sources` mapping uses [normalized absolute source
paths](#identifying-a-complete-example) as keys. Each entry describes the input
bytes, whether extraction covered the whole document successfully, and the
records currently saved for it. The catalog also exports this mapping as JSON in
`.rst_pipeline/inventory.json`. The top-level `schema` field identifies the
inventory JSON format and must contain the integer `1`; `sources` contains the
document entries. This excerpt shows how a source document, one extracted
example, its block metadata, and its file digests fit together. It uses the
`simple_decl.rst` example from [extracted files](#extracted-files):

```json
{
    "schema": 1,
    "sources": {
        "/work/examples/simple_decl.rst": {
            "source_hash": "b62aac170ee06d883eb523bf846dd135c5e6a0c08b5b5c6076b5689f92f73b5044c23028941e145325eca4a838b96ceb2bf00c11a8c3edee860c2077f9477fdc",
            "complete": true,
            "records": {
                "projects/Greeting_Demo/627e9167b788d0aec02e1ec5fdd6eec2/block_info.json": {
                    "block": {
                        "rst_file": "/work/examples/simple_decl.rst",
                        "project": "Greeting_Demo",
                        "main_file": "show_greeting.adb",
                        "source_files": ["greeting.ads", "show_greeting.adb"],
                        "project_filename": "main.gpr",
                        "project_main_file": "show_greeting.adb",
                        "accumulated_text_hash": "87a66df135ef12e2afddcb37d181f2fdba3e8644f6201c041df4be659c474be7f9382e73219d1e7037f7c7b82c47084c8ec2c43716f9971a3abf80baf69a737a",
                        "accumulated_text_hash_short": "627e9167b788d0aec02e1ec5fdd6eec2",
                        "effective_sources": {
                            "greeting.ads": "<greeting source digest>",
                            "show_greeting.adb": "<client source digest>"
                        }
                    },
                    "metadata_hash": "<block_info.json byte digest>",
                    "text_hash": "<block text digest>",
                    "files": {
                        "greeting.ads": "<greeting source digest>",
                        "show_greeting.adb": "<client source digest>",
                        "main.gpr": "<generated project digest>",
                        "main.adc": "<generated pragma digest>"
                    },
                    "fingerprint": "<extraction record fingerprint>",
                    "check": null
                }
            },
            "projects": {
                "Greeting_Demo": "<project fingerprint>"
            }
        }
    }
}
```

Read the JSON object above from the outside in. The absolute source path selects
the document. The relative `block_info.json` path selects one example within the
build directory. Its `block` contains the example's description, while `files`
contains digests of both sources and generated project files. The newly
extracted record has no saved checking summary, so `check` is `null`.

Look again at the value under the path for `simple_decl.rst`. The
`source_hash` beginning with `b62aac17` comes from the entire ReST file
shown earlier, including its Unix line endings and final newline. That
is why changing the line endings changes this value even if
`greeting.ads` comes out exactly as before. The angle brackets elsewhere
in the excerpt stand for digests whose values we do not need here.

The full entry also contains the remaining CodeBlock fields and the
source's `extraction` mapping. This successful full extraction needed no
`retained_records` for later cleanup. The table below describes the fields
you can encounter in a source entry. The JSON value `null` becomes
`None` when Python loads the entry.

| Field | Meaning |
| --- | --- |
| `source_hash` | The hash of the original ReST file bytes, before UTF-8 decoding and newline normalization. Changing the line endings changes this value even when the code examples stay the same. It can be `null` for an incomplete entry whose source hash is unknown. |
| `complete` | `True` only for a successful full extraction. Successful full extraction of a document without supported code blocks produces a complete entry with no records. Targeted extraction, handled block failures, and invalidation produce incomplete entries. |
| `records` | Relative `block_info.json` paths mapped to the saved information for each example. |
| `projects` | Project names mapped to digests calculated from the paths and record fingerprints of their current examples. |
| `retained_records` | An optional mapping that remembers which source produced earlier output for later cleanup. These rows are separate from current records and do not make those examples current for checking. |
| `extraction` | Optional information identifying the extractor implementation, toolchain configuration, and Python interpreter used for this source. A later run uses it to decide whether to reuse the saved entry, even for a document with no examples. |
| `parser_warnings` | Optional list of parser messages, in emission order. Incremental extraction prints them when it skips parsing this file. |

Each current record contains a copy of the
[block description](#code-block-declarations). Its `metadata_hash` comes from
the metadata file's bytes, and its `files` mapping associates each source
and generated-project filename with a hash of that file's bytes. Inventory
calculates `record["text_hash"]` from the UTF-8 bytes of
`record["block"]["text"]`. The validator repeats that calculation and
compares it with `record["text_hash"]`. The separate
`record["block"]["text_hash"]` is the hash field saved with the CodeBlock.

[record_fingerprint()](src/rst_code_example_pipeline/inventory.py) calculates
the record's `fingerprint` from its declarations and file digests. It omits
the saved block's own location, active state, the four derived hash fields,
and splitting information. For example, adding a line of prose before an
ordinary example's directive changes its line bounds and `metadata_hash`.
If the declarations and files stay the same, `fingerprint` stays the same.
For a diagnostic copy, `accumulation_failures` also enters the fingerprint.
The catalog uses this fingerprint when
[deciding whether to retain a
result](#updating-one-source-and-cleaning-older-output). The optional `check`
field summarizes the [saved checking
outcome](#keeping-a-record-of-checking-outcomes).

Several fields describe the same example at different stages. The
document's `source_hash` tells incremental extraction whether the input
document's bytes changed. The other fields answer more specific questions.

| Field | Decision it supports |
| --- | --- |
| [`accumulated_text_hash_short` and `accumulated_text_hash`](#identifying-a-complete-example) | Find the complete example's directory within its project and verify its saved files and settings. |
| [`key` inside `extraction`](#calculating-the-cache-key) | Find the splitting cache entry for this block's own source contents. |
| Inventory record's `fingerprint` | Decide whether the catalog can keep a result associated with the same example path after extraction. |
| [Checking result's `fingerprint`](#identifying-the-inputs-to-a-check) | Compare the files, settings, and tools for the current check against those of a saved result. Reuse also requires the recorded phases and logs. |
| [Chapter `evidence` and `inputs`](#reusing-a-complete-chapter) | Determine whether the same set of saved results still applies to the current checking inputs for a whole chapter. |

For the first client in `message_versions.rst`, editing the earlier
package declaration changes the complete example's files and directory.
The client's splitting key can stay the same because its own text and
splitting inputs stayed the same. With the extracted files left in place,
changing only the compiler used for checking can leave the inventory
record's fingerprint unchanged while changing the checking fingerprint.

#### Validating earlier extraction output

During [incremental selection](#selecting-documents-for-incremental-extraction),
the extractor checks whether a saved entry still describes the current
document and the files already extracted from it. Both the implementation
and the settings can affect that decision.

[extraction_cache.source_provenance()](
src/rst_code_example_pipeline/extraction_cache.py) identifies the extraction
implementation and toolchain configuration plus the interpreter's [cache
tag](https://docs.python.org/3/library/sys.html#sys.implementation). The
extractor saves that mapping as the document entry's `extraction` field,
even after a successful full extraction of a prose-only document. The
`extraction` field on a block instead describes that block's splitting
inputs and cache key. The selection file omits the document-level field.
If that field is missing or differs from the current implementation and
settings, the command selects the document for extraction again.

For a candidate not forced or named by a change hint,
[incremental._current()](src/rst_code_example_pipeline/incremental.py)
requires a complete source entry, matching source-level extraction
information, and matching original source bytes. It then compares every
record's metadata bytes and recorded file digests with the files now
present. An additional source or generated-project file with a recognized
suffix also requires a refresh. The method reconstructs saved block
objects without parsing the original document and compares each block's
current splitting inputs with its saved provenance.

For compiler-based splitting, validation uses [toolchain_setup.environment()](
src/rst_code_example_pipeline/toolchain_setup.py) to prepare temporary command
links and probe `gnatchop`. The context removes those links afterward. Probe
results are shared for blocks requesting the same GNAT selection within this
invocation. Manual splitting needs no compiler probe. If the command catches an
error while validating one document's saved entry, it selects that document for
extraction. Errors loading the inventory, validating scope or Git input, or
obtaining common extractor information can abort document selection. At this
stage the command may create temporary tool links. Inventory, example, and
checking selection writes occur later.

### Finding a record for a source location

A tool displaying an example from a ReST document may know its source path,
line number, and text without knowing its accumulated dependencies. It
needs to connect that location to the directory containing the matching
extracted files. Lookup searches the saved records and verifies a matching
directory's inputs before returning its path.

The lookup in the following diagram works directly with files on disk.
A directory kept only for cleanup can match if the metadata and files
pass the same checks. `check-code` uses the catalog's list of current
examples and excludes a directory kept only for cleanup.

```mermaid
flowchart TB
    input["Build directory, project, source path, and line index"]
    input --> lookup("find_block_directory()")
    lookup --> validate{"Exactly one matching example with verified files?"}
    validate -->|Yes| found["Verified example directory"]
    validate -->|No| missing["None"]
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a
    class input,found,missing data
    class lookup,validate code
```

[identities.find_block_directory()](src/rst_code_example_pipeline/identities.py)
searches a project's saved example directories, skipping `latest`. A candidate
must match the requested project and normalized source filename. Its saved line
range must contain the requested line. Its `accumulated_text_hash_short` must
match the directory name. Supplying a known `accumulated_text_hash_short`
restricts the search to that directory; supplying `None` permits lookup without
knowing the public reference in advance. The lookup excludes copies saved
for [diagnostic checking](#continuing-after-a-block-fails) because their
files describe incomplete source accumulation.

Lookup also recalculates `accumulated_text_hash` to verify the complete
saved inputs. It uses
[identities.saved_example_bytes()](src/rst_code_example_pipeline/identities.py)
to read and encode the source files named in `effective_sources`, or in
`source_files` when the accumulated source mapping is empty, together with
regular `.gpr` and `.adc` files directly inside the example directory. The
recalculated `accumulated_text_hash` must equal the saved value. Missing or
unreadable named files and mismatched accumulated hashes exclude that
candidate. A directory name matching `accumulated_text_hash_short` alone
does not verify its contents.

The saved source names determine which sources enter this comparison.
Compiler-generated source files that are not in that list, logs, object
files, and generated subdirectories are excluded. Checking an example can
therefore create build output without making that output part of the
complete-example hash.

The caller supplies a zero-based line index in the original source document.
The saved `line_start` is inclusive and `line_end` is exclusive. Relative
source filenames in saved metadata are resolved from the build directory;
the requested source path is resolved from the caller's working directory.

The caller can hash the exact UTF-8 bytes of the displayed block body,
including any trailing newline, and pass the result as `text_hash`.
For a candidate that otherwise matches, the function hashes the saved
`text` exactly as stored and compares the two hashes. Both calculations
preserve the body whitespace and newlines. The optional argument follows
`base_project_dir`. Omitting it skips only this body comparison. Lookup
still verifies the complete saved files.

Exactly one valid candidate is required. No match or multiple matches produce
`None`. If searching the project directory raises `OSError` or `ValueError`, the
function returns `None`. It skips individual candidates that raise `OSError`,
`ValueError`, or `TypeError`. Other loading or path-resolution errors can
propagate. A caller can read the matching metadata's
`accumulated_text_hash_short` to display the public reference or locate the
example in a source archive.

For example, an editor showing `with Ada.Text_IO;` on printed line 6 of
`first_steps.rst` passes index 5. In this example, `current_rst` is the
document text currently open in the editor. Parsing it computes the
block's `text_hash` from the de-indented body, including the newline
after `end Hello;`. The editor can pass that hash while leaving the
complete example reference unknown.

```python
from rst_code_example_pipeline.blocks import Block
from rst_code_example_pipeline.identities import find_block_directory

current_block = Block.get_blocks_from_rst("first_steps.rst", current_rst)[0]
body_hash = current_block.text_hash

example_directory = find_block_directory(
    "test_output",
    "Hello",
    "first_steps.rst",
    5,
    accumulated_text_hash_short=None,
    text_hash=body_hash,
)
```

For the settings in [the saved results example](#saved-results), this returns
the absolute path ending in
`test_output/projects/Hello/118ec30f455860e8e7e4cdaadec8550b`.

If the greeting in the editor changes to `Hello!`, the current body
has a different `text_hash`. Passing the old hash can still find the old
example because it matches the saved body. A match also supplies no
information about changes to an earlier declaration. To check the
current dependencies or tools, extract and check again.

### From extraction to checking

For each [selected record](#selecting-records-for-checking), `check-code`
reads `block_info.json` to find out which checks to run. It runs those
checks on the source and project files beside that description. By default
the command checks the catalog's current examples. With
`--extracted_projects` it uses the named selection file, validated against
the available inventory.

**Diagram focus:** Finish the extracted files and keep their record for
checking.

```mermaid
flowchart LR
    select("Select documents") --> parse("Parse blocks")
    parse --> sources("Split or reuse")
    sources --> snapshot("Write snapshots")
    snapshot --> inventory("Save inventory")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,parse,sources context
    class snapshot,inventory code
```

The following diagram separates the original document, the extracted files,
and the checking step. The source filenames come from the
[`simple_decl.rst` example](#extracted-files). `block_info.json` carries
the declarations that the checking command needs.
In this diagram, blue rectangles represent the document, extracted files,
and checking output. Orange rounded boxes represent extraction and checking.

```mermaid
flowchart TB
    document["simple_decl.rst"] --> extraction("analyze_file()")
    extraction --> sources["greeting.ads and show_greeting.adb"]
    extraction --> metadata["block_info.json"]
    extraction --> project["Generated project files"]
    catalog[("Catalog")] --> selected("Select example records")
    selection["Optional selection file"] --> selected
    selected --> checking("check-code")
    sources --> checking
    metadata --> checking
    project --> checking
    checking --> result["Saved checking results and logs"]
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a
    class document,sources,metadata,project,result,selection data
    class extraction,checking,selected code
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a
    class catalog store
```

## Checking

Checking tests the extracted examples according to their declarations and
saves the outcomes and logs. It can run independently of extraction and
does not reparse the original ReST document. The following diagram
highlights checking within the complete pipeline:

```mermaid
flowchart LR
    documents["ReST files"] --> extraction("Extraction")
    extraction --> examples["Example files"]
    examples --> checking("Checking")
    checking --> results["Results"]
    extraction -.- catalog[("Catalog")]
    catalog -.- checking
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class documents,extraction,catalog context
    class examples,results data
    class checking code
```

With [chapter reuse](#reusing-a-complete-chapter), `check-code` can report
saved results directly. The following diagram follows an example that
still needs an individual check. After preparing the tool environment
for that example, the checker opens a `CheckSession`. If a catalog
exists, the session remembers the current record's source document,
generation, metadata digest, and extraction fingerprint. When checking
reuses a saved result, the session verifies that the catalog record, the
metadata file, and the saved result still match what it read. The result
keeps its original timestamp. A fresh check saves a new result. See
[Keeping a record of checking outcomes](#keeping-a-record-of-checking-outcomes).

```mermaid
flowchart LR
    select("Select records") --> prepare("Prepare check")
    prepare --> reuse{"Reuse result?"}
    reuse -->|No| run("Run checks")
    run --> save("Save result")
    reuse -->|Yes| confirm("Confirm saved result")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,prepare,reuse,run,save,confirm code
```

The diagram above describes blocks that request checking. A no-check
declaration skips preparation and result saving, as explained under
[running the requested checks](#running-the-requested-checks). Independent
records can follow this pipeline in parallel. The result-saving steps use
the [shared catalog](#shared-catalog-storage) when one exists.

### Selecting records for checking

Checking can cover every current example in a build directory or a subset
chosen during extraction. A saved selection identifies that subset by
project and, when available, by exact example record. This lets extraction
and checking run separately while agreeing on which examples to process.

**Diagram focus:** Choose the extracted records that enter checking.

```mermaid
flowchart LR
    select("Select records") --> prepare("Prepare check")
    prepare --> reuse{"Reuse result?"}
    reuse -->|No| run("Run checks")
    run --> save("Save result")
    reuse -->|Yes| confirm("Confirm saved result")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class prepare,reuse,run,save,confirm context
    class select code
```

The selection file controls the search as follows.

| Selection | Examples considered for checking |
| --- | --- |
| No selection file | All current examples in the build directory. |
| Selection without `records` | Current examples in the project subtrees named by `projects`. |
| Selection with `"records": {}` | None. |
| Selection listing exact paths in `records` | The current examples at those paths. The `projects` mapping does not filter or add paths. |

The [ProjectsList class](src/rst_code_example_pipeline/extract_projects.py)
represents the selection exchanged by extraction and checking. Its
`projects` mapping names projects. Its optional `records` mapping groups
relative `block_info.json` paths under normalized absolute source filenames,
even when the selection file is stored outside the build directory.

For example, this is a complete minimal selection for the `Greeting_Demo`
record. As in the inventory example, the source document's path is absolute
and the metadata path is relative to the build directory:

```json
{
    "projects": {
        "Greeting_Demo": true
    },
    "records": {
        "/work/examples/simple_decl.rst": [
            "projects/Greeting_Demo/627e9167b788d0aec02e1ec5fdd6eec2/block_info.json"
        ]
    }
}
```

For this selection, `check-code` resolves the `Greeting_Demo` path
relative to `test_output` and looks for it in the current catalog
records for `simple_decl.rst`. It opens `block_info.json` at that path
only if the catalog confirms that the record is current for that
document. A file left on disk after its catalog record is removed
therefore cannot be checked through this selection.

The `projects` mapping names the project, and `records` identifies the exact
example to check. This minimal form is supported by ProjectsList. Extraction
normally also adds a `sources` mapping with the selected source descriptions and
record details shown in the [inventory
example](#information-recorded-for-each-document). That mapping describes the
selected subset; it is not the complete persistent inventory. It omits
source-level extraction provenance and cleanup-only rows.

To extract and then check just the `Greeting_Demo` example, use the
same selection path with both commands. `extract-code` writes it and
`check-code` reads it through the `--extracted_projects` option.

```sh
extract-code --build-dir test_output \
  --extracted_projects test_output/selected.json simple_decl.rst
check-code --build-dir test_output \
  --extracted_projects test_output/selected.json
```

If you repeat the `extract-code` command above, it starts a new selection
and adds the records it extracts from `simple_decl.rst`. On an incremental
run with `--check-unchanged`, it starts with the records of the documents
it can skip, then adds the records from the documents it extracts.

The `analyze_file()` API loads an existing selection
and replaces only the entry for the document it is processing through
[ProjectsList.replace_records()](
src/rst_code_example_pipeline/extract_projects.py). It keeps other source
entries and captures their saved record paths if the selection names only
projects.

[refresh_inventory()](src/rst_code_example_pipeline/extract_projects.py)
normalizes and deduplicates selected paths, loads catalog entries for the
selected documents, and rebuilds the selection's source descriptions and
project names. Suppose a selected path exists on disk but the document's
catalog entry omits it. The method can include a description of that path
in the selection while leaving the current catalog records unchanged.
`check-code` reports an error for that path because it is absent from the
current catalog. When the document has no entry at all, the refresh can
save an incomplete inventory entry for it.

Generated selections omit cleanup-only rows and source-level extraction
information. [to_json_file()](src/rst_code_example_pipeline/extract_projects.py)
writes the selection to its own JSON file.

[check_projects.get_projects()](src/rst_code_example_pipeline/check_projects.py)
first constructs an Inventory without loading source payloads, validating any
existing catalog's schema and core paths. A named selection file must
exist, be a regular file, and contain a valid selection. A selection with
`"records": {}` checks zero examples without initializing a missing catalog.
If the catalog is missing and the request needs records, the function
first scans the saved files. It
[initializes the catalog](#initializing-the-catalog-from-saved-files) if
that scan finds current records or discovery errors, then uses it to
locate the requested records.

For explicit `records`, the function resolves literal paths within the
build root and considers each resolved path once. The source named for
each path in the selection must agree with the source in its metadata.
When a catalog exists, that path must also be current for the same source
in the catalog.

The function looks up each description in `sources` using the selected
path as written. If different spellings resolve to the same file but give
conflicting details, it reports an error.
[get_blocks()](src/rst_code_example_pipeline/check_projects.py) opens the
metadata and compares its source with the selection. If `sources`
supplies a saved metadata digest, it also compares that digest with the
file. For blocks that request checks, `CheckSession` compares the
metadata file with the catalog record before checking.

When searching a project or the full catalog, `get_projects()` passes the
selected `block_info.json` paths and catalog digests to `get_blocks()`,
which compares each digest with the file on disk. A saved discovery
error is reported when its path is in the search scope. These searches
use literal filesystem-encoded keys and select current catalog records,
including copies saved for [diagnostic checking](
#continuing-after-a-block-fails).
If no catalog is established, discovery searches the example directories
directly. A catalog error is reported to the caller.

[check_projects()](src/rst_code_example_pipeline/check_projects.py) skips
inactive records. Discovery failures, handled exceptions, and unsuccessful
checks produce an error status. After the run, it rewrites a nonempty selection
with source descriptions if it found every selected path and caught no exception
while checking an example or saving its result.

For example, if the `Greeting_Demo` build finishes and fails, its
`block_info.json` path remains selected. In `sources`, the entry for
`simple_decl.rst` retains that record and gets the saved `check` summary
with `status_ok` set to `false`. If discovery skips a path or the command
catches an exception while checking or saving a block, it leaves the
selection file alone. The refresh is a separate file write and can
fail after some results have been saved to the catalog.

### Checking independent examples in parallel

Checks of separate example directories can run at the same time. Parallel
checking distributes selected records among a limited number of worker
processes, while the parent process collects their outcomes and diagnostics.
Each worker uses the same checking procedure as a sequential run. The
[per-example lock](#serializing-checks-of-one-example) coordinates workers
and other commands that select the same directory.

The parent submits `Greeting_Demo` first and `Hello` second in the
following diagram. Suppose `Hello` finishes first. Each worker commits
its fresh result and writes the result export before returning its
messages. The parent still displays the `Greeting_Demo` messages first.

```mermaid
sequenceDiagram
    participant P as Parent process
    participant G as Greeting_Demo worker
    participant H as Hello worker
    participant C as Catalog
    P->>G: Submit first check
    P->>H: Submit second check
    H->>C: Commit Hello result
    Note over H: Export Hello block_checks.json
    H-->>P: Return Hello messages
    Note over P: Wait for the first check
    G->>C: Commit Greeting_Demo result
    Note over G: Export Greeting_Demo block_checks.json
    G-->>P: Return Greeting_Demo messages
    Note over P: Print Greeting_Demo messages, then Hello messages
    P->>C: Refresh the build directory's inventory.json
```

With a catalog, each worker saves the result under its own example
reference and exports `block_checks.json` beside that example's metadata.
After the workers finish, the parent refreshes `inventory.json` for the
build directory from the committed results. This avoids rewriting the full
inventory each time a worker saves one result. The parent attempts the
refresh even if a worker reports an error.

[check_projects.check_projects()](
src/rst_code_example_pipeline/check_projects.py) controls scheduling for
`check-code`. Its positive `jobs` argument defaults to one. It first discovers
records, excludes inactive blocks, resolves metadata paths through symbolic
links, and keeps each resulting path once. It sorts work by project name and
then resolved metadata path. The count reported for a project in verbose output
describes that project's resulting work list.

If you enable [chapter reuse](#reusing-a-complete-chapter), some of those
examples may already have results the main `check-code` process can
report. It schedules only the examples that still need checking. If it
can reuse every result, it reports them in their usual order without
opening a process pool, even when `jobs` exceeds one.

With `jobs=1`, the function calls its local [check_block()
helper](src/rst_code_example_pipeline/check_projects.py) in the same process
for each outstanding check. Larger counts use [ProcessPoolExecutor](
https://docs.python.org/3/library/concurrent.futures.html#concurrent.futures.ProcessPoolExecutor)
with Python's [spawn start method](
https://docs.python.org/3/library/multiprocessing.html#contexts-and-start-methods).
Each worker starts a separate interpreter and can handle multiple tasks. The
parent limits the number of these worker processes to `jobs`; tools launched by
a worker may create more processes or threads. Python API callers using parallel
mode must follow the start method's requirement for a safely importable main
module, usually with an `if __name__ == "__main__"` entry guard. The installed
command already supplies its entry guard.

From the directory containing `simple_decl.rst` and `first_steps.rst`,
save a selection containing `Greeting_Demo` and `Hello`, then check
those records with two workers. Use the existing `test_output` directory
from the walkthroughs.

```sh
extract-code --build-dir test_output \
  --extracted_projects test_output/selected.json \
  simple_decl.rst first_steps.rst
check-code --build-dir test_output \
  --extracted_projects test_output/selected.json --jobs 2 --verbose
```

The parent prints the diagnostics for `Greeting_Demo` before those for
`Hello`, regardless of which worker finishes first.

#### Passing options into a worker

A worker starts in a separate Python interpreter, so it needs an explicit
copy of the selected record and checking configuration. Passing those
options with each task keeps its requested tools and checking behavior
consistent with the parent command.

**Diagram focus:** Pass the selected record and checking options to a worker.

```mermaid
flowchart TB
    select("Select records") --> parent("Parent submits task")
    parent -->|Copied CodeBlock, metadata path, and CheckOptions| worker
    worker("Worker receives task") --> prepare("Prepare check")
    prepare --> reuse{"Reuse result?"}
    reuse -->|No| run("Run checks")
    run --> save("Save result")
    reuse -->|Yes| confirm("Confirm saved result")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class reuse,run,save,confirm context
    class select,parent,worker,prepare code
```

Before submitting tasks, the parent calls
[workers.capture_options()](src/rst_code_example_pipeline/workers.py). It copies
verbosity, diagnostic settings, column limit, force and reuse flags, and the
toolchain configuration into a
[CheckOptions](src/rst_code_example_pipeline/workers.py) object. Configuration
is serialized JSON containing paths, defaults, and version lists. Each task
receives that object, a copied `CodeBlock`, and the resolved metadata filename.
It receives no open catalog connection and does not depend on module changes
inherited from the parent.

[workers.check_record()](src/rst_code_example_pipeline/workers.py) saves the
worker process's earlier configuration, installs the supplied configuration, and
redirects standard output and error to separate text buffers. It calls the same
public [check_code_block.check_block()](
src/rst_code_example_pipeline/check_code_block.py) API used for inline checking.
The worker attempts to restore its working directory and earlier configuration
in a `finally` clause, so later tasks in that process can begin with the prior
values. An error during restoration can escape instead of producing a result.

For an existing catalog,
[CheckSession](src/rst_code_example_pipeline/inventory.py) compares the supplied
block's serialized fields with a `CodeBlock` reconstructed from the current
metadata bytes before any tool-version probe. It detects declarations
that changed while the block was queued. While the worker is running,
extraction can still replace or remove the current record. The session
[checks the record again before saving](#keeping-a-record-of-checking-outcomes).
The declaration comparison requires a catalog. No-check blocks return
before opening a session or preparing tools.

### Serializing checks of one example

Two checking commands can select the same example directory at the same
time. Because both can write build files, logs, and results, they must take
turns for that directory. An example lock enforces this while allowing
checks of different directories to proceed independently.

**Diagram focus:** Hold the example lock across preparation, reuse, checks, and
saving.

```mermaid
flowchart LR
    select("Select records") --> prepare("Prepare check")
    prepare --> reuse{"Reuse result?"}
    reuse -->|No| run("Run checks")
    run --> save("Save result")
    reuse -->|Yes| confirm("Confirm saved result")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select context
    class prepare,reuse,run,save,confirm code
```

The public checking function uses
[execution.check_record()](src/rst_code_example_pipeline/execution.py) to lock
the resolved metadata directory before it prepares the tool environment. The
lock lives in that example's `.rst_pipeline/check.lock`, independently of
whether a catalog exists. Both checking commands hold it across result lookup,
tool execution, generated-file cleanup, and result publication. This lets
different examples proceed independently while separate invocations checking the
same resolved directory wait for each other.

The helper uses an exclusive local
[flock](https://docs.python.org/3/library/fcntl.html#fcntl.flock) with no
overall wait deadline. Its state directory and lock file must not be symlinks,
and its lock must be a regular file. It closes descriptors on exit but keeps the
lock file between calls. Do not unlink that file while a checking process may
use it: a new file at the same path would no longer be the file another process
locked. The pipeline uses separate locks for checking files, document
extraction, and catalog writes.

| Lock | Work it protects | When another command needs to wait |
| --- | --- | --- |
| Per-example checking lock | Tool setup, result lookup, checks, and result saving for one example directory. | Another check of that same directory waits. Checks of other directories can proceed. |
| [Extraction lock](#handling-extraction-failures) | Preparing and writing examples and updating the inventory for one document in a build directory. | Another document extraction in that build directory waits. A check of `Hello` does not hold this lock. |
| [Catalog writer lock](#recovering-catalog-storage-and-exports) | Catalog transactions and their JSON exports. | Writers sharing a build directory wait up to one second by default. A parallel worker can wait up to five seconds per attempt. |

While one command checks `Hello`, a second check of `Hello` waits for the
example lock before preparing tools. An extractor can process source files
during that check. It may have to wait for the catalog writer lock if
the checker is saving a result at the same time.

Abrupt worker death can release its lock while external tools remain
alive. The pipeline does not guarantee external-process termination,
safe automatic retry, or a rollback of all filesystem changes after
interruption.

### Toolchain setup

Examples can request different versions of the development tools. The
pipeline must use the same installed executable when it probes a tool,
identifies cached inputs, and runs the requested command, so the saved
checking inputs describe the tools actually used.

**Diagram focus:** Prepare the tools used for the check.

```mermaid
flowchart LR
    select("Select records") --> prepare("Prepare check")
    prepare --> reuse{"Reuse result?"}
    reuse -->|No| run("Run checks")
    run --> save("Save result")
    reuse -->|Yes| confirm("Confirm saved result")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,reuse,run,save,confirm context
    class prepare code
```

[toolchain_setup.environment()](
src/rst_code_example_pipeline/toolchain_setup.py) provides subprocess variables
and temporary command links for that purpose. It copies the parent process's
variables and uses each block's requested versions with installation directories
from [toolchain_info](src/rst_code_example_pipeline/toolchain_info.py) and
[toolchain.ini](src/rst_code_example_pipeline/data/toolchain.ini). It leaves
`os.environ` and the shared links for the selected and default versions in
place. Direct callers can use
[set_toolchain()](src/rst_code_example_pipeline/toolchain_setup.py) and
[reset_toolchain()](src/rst_code_example_pipeline/toolchain_setup.py) to change
the shared links that select a version of a tool family.

The pipeline invokes development tools installed separately from the
package. Configure their installation directories and default version
labels in [toolchain.ini](src/rst_code_example_pipeline/data/toolchain.ini).
The three tool families provide the following commands:

| Family | Commands | Role |
| --- | --- | --- |
| GNAT | `gcc`, `gnat`, `gnatchop` | Compile and check Ada code, report tool versions, and split compilation units into source files. |
| GNATprove | `gnatprove` | Perform Ada proof checking and clean its generated files. |
| GPRbuild | `gprbuild`, `gprclean` | Build examples using generated project files and clean build output. |

For the `Hello` walkthrough, this `toolchain.ini` supplies one configured
release per family. Set `root` to the directory containing your
installations. The version labels below match the examples in this
document.

```ini
[toolchain_path]
root = /opt/ada
selected = /opt/ada/selected
default = /opt/ada/default

[default_version]
gnat = 16.1.0-1
gnatprove = 16.1.0-1
gprbuild = 26.0.0-1

[toolchains]
gnat = 16.1.0-1
gnatprove = 16.1.0-1
gprbuild = 26.0.0-1
```

The GNAT commands are in
`/opt/ada/gnat/16.1.0-1/bin/`, for example. Extraction uses `gnatchop`.
Checking uses `gcc` for syntax, `gprbuild` for the build, and the compiled
program for the run. It also uses `gnat` for version identification and
requires `gprclean` and `gnatprove` for the cleanup of an Ada project.
The walkthrough requests no proof.

C examples use `gcc` for compilation. The saved `["default", "16.1.0-1"]`
in the `Hello` example means the author omitted `gnat=` and `16.1.0-1` was
the default at extraction. If the default changes, checking uses the newly
configured default. With `gnat=16.1.0-1`, the parser saves
`["selected", "16.1.0-1"]`, and checking still requires that release.
[version()](src/rst_code_example_pipeline/toolchain_setup.py) returns the
release label, separately from the executable's measured version banner.

The context examines all three families. If the author selects a particular
release, its configured `family/version/bin` directory must exist and contain
every known command in that family, even when the immediate operation uses a
tool from another family. If an explicitly selected directory or command is
missing, environment() raises FileNotFoundError. Default commands can fall back
to the remaining inherited executable search path when their configured
executable is unavailable. An operation can proceed if a default command it does
not need is missing. The caller specifies which commands it requires.

Before resolving fallback commands, the context removes inherited [PATH](
https://pubs.opengroup.org/onlinepubs/9799919799/basedefs/V1_chap08.html#tag_08_03)
entries at or below the configured shared `selected` and `default` paths after
making those entries absolute. It creates a temporary directory with links to
the chosen executables and places it first on the subprocess PATH, followed by
available configured tool directories and the remaining inherited entries. Thus
a driver that searches PATH for another known command uses the same choices. If
an external tool invokes an executable by absolute path, changing `PATH` does
not affect that choice.

[executable()](src/rst_code_example_pipeline/toolchain_setup.py) resolves
command links to their target paths. Version probes, checking fingerprints, and
splitting provenance use those paths rather than temporary link names.
Compiler-based splitting passes the same environment to input probing and
`gnatchop`; manual splitting needs no compiler environment. Wait for
subprocesses using the temporary links to finish before leaving the `with`
block. Context exit removes the links while any subprocess that outlives the
context continues to run.

To choose proof switches,
[_check_block()](src/rst_code_example_pipeline/check_code_block.py) reads
the version line printed by `gnatprove --version`. It looks for the first
version number starting at a [word
boundary](https://docs.python.org/3/library/re.html#regular-expression-syntax)
with a nonzero first digit, a period, and at least one following digit,
such as `12.1`. A major version of 12 selects the GNATprove 12 flags.
If the line contains no matching version number, the helper selects those
flags only when the configured or requested release label starts with
`12`. A bare `12` or `0.0w` does not match the pattern. The checker saves
the first line of `gnatprove --version` in `PROVE.version`. When it runs
a fresh proof and has version output, it also saves the full report in
`PROVE.version_report`. The report lists the provers that GNATprove found
and their reported versions. An individual proof may use only some of them.
The proof fingerprint also includes the remaining lines of the version
output, which can identify changes to bundled provers.

### Identifying the inputs to a check

A saved checking result describes particular source files, settings, and
tools. Before reusing it, checking needs a way to recognize whether those
inputs still match. It combines the relevant inputs into a fingerprint that
can be compared with the fingerprint recorded by an earlier check.

**Diagram focus:** Identify the inputs before deciding whether to reuse a
result.

```mermaid
flowchart LR
    select("Select records") --> prepare("Prepare check")
    prepare --> reuse{"Reuse result?"}
    reuse -->|No| run("Run checks")
    run --> save("Save result")
    reuse -->|Yes| confirm("Confirm saved result")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,run,save,confirm context
    class prepare,reuse code
```

The [cache.input_fingerprint() function](src/rst_code_example_pipeline/cache.py)
calculates a fingerprint from the inputs used to decide whether a saved
result still applies. Its caller has already changed into the example's
directory. It includes:

- The `CodeBlock` fields, including all four local and accumulated hash
  fields, the source digests in `effective_sources`, and any saved
  `accumulation_failures`. The block's own document path, line bounds,
  and active state are excluded.
  [CodeBlock.extraction](src/rst_code_example_pipeline/blocks.py),
  which keeps a record of the block's source-splitting inputs, is excluded too.
- The contents of the block's named source and project files, plus regular
  files in the current directory ending in `.adb`, `.ads`, `.c`, `.h`, `.gpr`,
  or `.adc`. This also covers accumulated sources from earlier blocks.
- For C, GCC preprocesses each translation unit in the checking environment.
  Suppose a program prints `ANSWER` from `answer.h`. Changing the header
  from `#define ANSWER 41` to `#define ANSWER 42` changes the program
  that GCC sees. The checker detects the change in the preprocessor's
  output and runs the example again. Its `run.log` now contains `42`,
  although the ReST file is unchanged. The checker also compares the
  preprocessor's diagnostics, so a change to a warning can invalidate a
  result even if the preprocessed source stays the same. A precompiled
  header requires a fresh check. So does linking with `LIBRARY_PATH`,
  since a linker script can refer to other files.
- For Ada, source splitting and checking both depend on [configuration
  pragmas](#calculating-the-cache-key) supplied through `-gnatec`. A relative
  filename or an unrecognized compiler switch requires fresh work. A build
  or proof using an external `GPR_CONFIG` runs again because that project
  can introduce more compiler inputs.
- The syntax check's `max_columns` setting.
- The resolved executable path and version string of each relevant tool.
  Ada checks require identities for `gcc` and `gnat`; Ada builds and proofs
  also require `gprbuild`, and proofs require `gnatprove`. C checks require
  `gcc`. Their roles and version selection are explained under
  [toolchain setup](#toolchain-setup).
- For a SPARK proof, the checker reads the full GNATprove version report.
  It also examines the proof driver and its private tools, libraries,
  include files, and SPARK data. For each, it uses the filesystem
  identity, size, mode, and modification and change times. These
  identities are local to the current boot, so the checker includes the
  Linux boot ID. Installing a replacement tool or rebooting can therefore
  require a fresh proof even if the Ada source stays the same. If the
  checker cannot identify the bundled GNATprove tools, it also requires
  a fresh proof. For example, it looks for an executable `gnat2why` in
  the installation's `libexec/spark/bin/` directory. Before starting a
  fresh proof it cleans the project's earlier proof products with
  `gnatprove -P <proof-project> --clean`. If cleanup
  fails, it stops, and the next check must try again.
- Even with the same compiler and sources, a later checker may reach a
  different result. For example, an edit to
  [compiler_inputs.py](src/rst_code_example_pipeline/compiler_inputs.py)
  can change which external inputs the checker discovers. The
  [checker_revision() function](src/rst_code_example_pipeline/cache.py)
  hashes that code along with the files that implement checking, saved
  results, [chapter reuse](src/rst_code_example_pipeline/chapter_checks.py),
  example locking, toolchain setup, and shared configuration. Changing
  any of those files invalidates the saved checking fingerprint.

If [toolchain setup](#toolchain-setup) cannot find a required executable,
it raises an error before checking runs any phases or saves a result.

After setup succeeds, a failed version probe for a tool needed by the
fingerprint can still leave the fingerprint unknown. Unreadable inputs
or serialization errors can also make the function return `None`.
`check_block()` attempts fresh checks in those cases. If the checks run
and their result can be saved, it has a null fingerprint and cannot be
reused. The fingerprint describes the files available to checking.
To reflect an edit to the original document, extraction must run first.

### Reusing a saved result

Checking can reuse a saved outcome when it matches the current inputs and
contains the required phase results and supporting data. The individual checker
sets up the required tools and attempts a `--version` probe for `gcc`,
`gnat`, `gnatprove`, and `gprbuild`. The
[input fingerprint](#identifying-the-inputs-to-a-check) requires only
the identities relevant to the request. For example, a C check needs
the `gcc` identity. An Ada build needs `gcc`, `gnat`, and `gprbuild`.
An Ada proof request also needs the `gnatprove` identity. On a
cache hit, checking skips syntax compilation, build, program execution,
and proof.

**Diagram focus:** Choose between a compatible saved result and fresh checks.

```mermaid
flowchart LR
    select("Select records") --> prepare("Prepare check")
    prepare --> reuse{"Reuse result?"}
    reuse -->|No| run("Run checks")
    run --> save("Save result")
    reuse -->|Yes| confirm("Confirm saved result")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,prepare,run,save,confirm context
    class reuse code
```

[CheckSession.load()](#keeping-a-record-of-checking-outcomes) first checks the
timestamps saved with the whole result and each recorded phase. The
[cache.can_reuse() function](src/rst_code_example_pipeline/cache.py) then
compares the current fingerprint with the one in the loaded `BlockCheck` and
checks whether its phase records support reuse. It runs no compiler or prover
and does not read source contents. It checks that:

- The current fingerprint is available and matches the saved fingerprint.
- The overall status and each recorded phase status are Boolean values.
  A saved overall success cannot contain a failed phase.
- The saved `completed_checks` list matches the phase names actually present,
  and the phases required by the current block declarations are present.
- For a block that is not syntax-only, any recorded build has an integer
  command exit code consistent with its status and the example's declared
  expectation of a compilation error. A saved build without that exit code
  cannot be reused for such a block.
- The run phase is present for a runnable Ada or C example unless syntax or
  build checking failed, or an expected compiler error produced a nonzero
  exit code.
- Build and run phases name diagnostic logs, as do Ada proof phases. Every
  referenced log exists as a regular file in the current working directory
  or at the specified absolute path. The function does not inspect log
  contents.

Both passing and failing overall outcomes can be reused. A compatible
saved failure reports the original messages and still causes the command to
fail. The result must contain its ordered `diagnostics` list, which can be
empty. Older records without that field receive a fresh check. A result
without an input fingerprint can be loaded, but cannot pass this reuse
check. The checking commands' `--force` option bypasses reuse while
continuing to honor no-check declarations.

When a block carries [saved accumulation failures](
#continuing-after-a-block-fails), checking runs the requested checks
afresh each time. This produces current tool diagnostics for the
available files alongside the errors reported by extraction.

#### Reusing a complete chapter

If the first build stops just after extracting the
[`Hello` example](#the-hello-example), the inventory can already show
that the extractor found every block in `first_steps.rst`. The checker
still has to build and run the program.
It keeps a separate record when it finishes checking the whole chapter,
so a later run can tell how far the build got. A failed example still
counts as checked. If eleven examples passed and the twelfth failed,
the next run can reuse all twelve results and report the error from the
twelfth example.

To see how this works for `Hello`, start in the directory containing
`first_steps.rst`, with an empty `test_output` directory. The first
command tells the extractor to include the example in its selection even
on a later run when it can skip parsing the chapter. The second command
reads that selection and checks the example.

```sh
extract-code --build-dir test_output --by-content --check-unchanged \
  --extracted_projects test_output/selected.json first_steps.rst
check-code --build-dir test_output --reuse-chapters \
  --extracted_projects test_output/selected.json
```

On the first run the extractor parses the chapter and the checker builds
and runs `Hello`. Open `run.log` in the example's directory and you will
find the greeting `Hello`. Now keep `test_output` and run the same two
commands again. With the files, tools, and settings unchanged, the
extractor skips parsing and the checker can report the saved outcome
without starting a worker.
A successful `check-code` exits silently with status zero by default.
With `--verbose`, it tells you that the block was already checked.

For the third run, add the sentence “The program below prints a greeting.”
and a blank line immediately above the `Hello` directive. The extractor
has to read the chapter again to find the block at its new line. The
program itself still says exactly what it did on the first run. You can
see how the checker handled that edit by comparing the three saved
values below. The table shows the first eight characters of each value.

| Run | Document's `source_hash` | `checked_sources.evidence` | `checked_sources.inputs` |
| --- | --- | --- | --- |
| First build | `675b2d78` | `e9bc65f7` | `928ea757` |
| Same commands, no edit | `675b2d78` | `e9bc65f7` | `928ea757` |
| Two lines added above the block | `d18c91b2` | `7bba5047` | `928ea757` |

Compare the first two rows. On the second run, the extractor found the
same [`source_hash`](#information-recorded-for-each-document) and could
skip parsing once it had verified the saved output. The checker, in
turn, compared that chapter's current `evidence` and `inputs` with the
two values it had saved when it finished checking `first_steps.rst`.
Both matched, so it could report the saved result for `Hello`.

Now follow `Hello` into the third row. Adding prose changed the bytes of
`first_steps.rst`, so its `source_hash` changed from `675b2d78` to
`d18c91b2`. The edit also moved the directive from line 4 to line 6.
The extractor saved that new location in the example's metadata, which
helps explain why the catalog's `evidence` changed from `e9bc65f7` to
`7bba5047`.

The `evidence` value identifies the extraction generation and the results
the checker examined for that generation. For each active example, in
record path order, it covers the path, the metadata digest, the saved
result, and whether the inventory summary agrees with that result.
Before marking the chapter complete, the
[catalog](src/rst_code_example_pipeline/catalog.py) verifies that it
still holds that same evidence.

In the last column, `inputs` stayed at `928ea757`. Moving the directive
left `hello.adb` just as it was and changed nothing about how to check it.
For the chapter as a whole, `inputs` covers the checker
revision and Ada column limit. For each example that needs checking, it
also covers the record path, extracted file hashes, relevant tools, and
external compiler inputs. Tightening the column limit could therefore
require a fresh check even if we left the chapter itself untouched.

On the third run, the changed `evidence` meant the checker had to look
at `Hello` individually. The main `check-code` process compared the
current fingerprint for `Hello` with the one in the example's saved
result. They matched, so the checker kept the result and its original
timestamp.
There was no need to build or run `Hello` again. Had the example failed,
the checker could have reported its
[saved diagnostics](#returning-results-and-diagnostics) at the new location.

[ChapterChecks](src/rst_code_example_pipeline/chapter_checks.py) can do
this comparison for a fully extracted chapter when the selection includes
every active example. A block declared to skip checking needs no saved
result. Even a chapter with no examples can be marked complete. For each
example that needs checking, the checker verifies the metadata under the
example lock and looks for the saved diagnostics, valid timestamps, and
any logs the result names. Chapters that use the same tools share the
version queries. For C examples the checker still runs the preprocessor
to find out whether the headers GCC would use have changed.

Suppose just one example's `run.log` is missing. The checker can rerun
that example and report the other saved results in their usual order. It
can also pick up individual results from a chapter interrupted partway
through checking. A partial selection or a chapter with
[accumulation failures](#continuing-after-a-block-fails) goes through
individual checking. If the catalog result is malformed or the selected
metadata changes during checking, the checker reports an error. To
request fresh checks, pass `--force` to `check-code`.

### Running the requested checks

A fresh check executes the syntax, build, run, or proof steps required by
the example's declarations. Those declarations determine which operations
to perform and whether particular failures are expected. Checking keeps a
record of the outcome of each completed phase for later inspection and reuse.

**Diagram focus:** Run the checks required by the selected declarations.

```mermaid
flowchart LR
    select("Select records") --> prepare("Prepare check")
    prepare --> reuse{"Reuse result?"}
    reuse -->|No| run("Run checks")
    run --> save("Save result")
    reuse -->|Yes| confirm("Confirm saved result")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,prepare,reuse,save,confirm context
    class run code
```

The `check-code` command uses [check_projects.check_projects()](
src/rst_code_example_pipeline/check_projects.py) to [find selected
records](#selecting-records-for-checking) and check active examples. Without a
selection it queries all current catalog records. Directory scanning is a
fallback only if no catalog was established. The `check-block` command instead
takes individual paths and also checks examples marked inactive. Both routes
call [check_code_block.check_block()](
src/rst_code_example_pipeline/check_code_block.py), which performs the work and
returns `True` when there is an error.

To check just the earlier `Greeting_Demo` example, run the following from
the directory containing `test_output`. The argument is its saved
`block_info.json` path:

```sh
check-block test_output/projects/Greeting_Demo/\
627e9167b788d0aec02e1ec5fdd6eec2/block_info.json
```

If the block description records [accumulation failures](
#continuing-after-a-block-fails), `check_block()` reports each saved failure
before preparing the tools. It runs the requested checks afresh with the
available sources and marks the overall result as failed. A no-check
declaration still skips the tools. If that block has accumulation
failures, `check_block()` reports them and returns an error flag before
opening a lock or saving a checking result.

For a block that requests checks, `check_block()` locks the resolved
metadata directory, prepares a tool environment, and calls
[_check_block()](src/rst_code_example_pipeline/check_code_block.py). That
helper changes into the metadata directory and checks whether any run
class names a different language from the block. Such a declaration is
an error. A fresh check reports it directly, and a reused result includes
the saved diagnostic.

To decide whether it can reuse the result, the helper opens the checking
session. When reuse is enabled for the block, it loads the previous
result before probing the tools. If that result comes from the catalog,
invalid data stops the check. If it comes from a standalone result file
that the checker cannot use, the checker runs the example's checks afresh.

On return or exception, the public wrapper runs context cleanup and attempts to
restore its caller's directory. Cleanup or restoration errors can propagate and
replace an earlier exception.

When `_check_block()` runs fresh checks, it keeps a record of the outcome
of each phase it performs.

| Phase name | What the checking function does |
| --- | --- |
| `ACCUMULATION` | It records a failure if an earlier block in the same project failed to extract. The requested tool phases follow their usual rules. |
| `SYNTAX` | For Ada and C, it invokes the compiler on the example's own source files, unless `nosyntax-check` suppresses this phase. For other languages, it can report success for this phase without checking source syntax. The `max_columns` setting affects the Ada syntax command only. |
| `BUILD` | It builds a requested Ada or C example. A request to run also requests a build. For C, it passes the `*.c` files to GCC in sorted filename order for compilation or linking. |
| `RUN` | It runs the executable if a run was requested, the build succeeds, and syntax checking reports no error. If a build expected to fail succeeds, the checker can run the program and report the unmet expectation in `BUTTONS`. |
| `PROVE` | It invokes the Ada prover when requested, independently of the build. If proof is requested for another language, it keeps a record of a failed phase. |
| `BUTTONS` | It checks the example's declarations, including whether a required expected failure actually happened, and includes any wrong-language errors reported earlier. |

For example, the following block asks to run a program whose build is
expected to fail. It suppresses the separate syntax check so the build
is the first compiler phase.

```rst
.. code:: ada run_button project=Failing_Build main=failing_build.adb
    :class: ada-expect-compile-error, nosyntax-check

    procedure Failing_Build is
    begin
       Missing_Name;
    end Failing_Build;
```

The build command returns a nonzero exit code because `Missing_Name`
is undeclared. The checker saves that code in `checks.BUILD.returncode`
and sets `checks.BUILD.status_ok` to `true` because the failure was
expected. It omits `RUN` and reports success in `BUTTONS` if the other
declarations are valid. If you replace `Missing_Name;` with `null;`,
the build succeeds and the checker attempts the run. The `BUTTONS`
phase then marks the example unsuccessful because the expected build
failure did not happen.

For a syntax-only example, `check_block()` saves the outcome and returns
after the syntax step. If the block declares both `ada-syntax-only` and
`nosyntax-check`, no phase runs. Assuming tool setup and publication succeed
and there is no accumulation error or wrong-language run class, the
command saves `status_ok: true` with an empty `checks` mapping and
`completed_checks` list.

For other blocks, `check_block()` still attempts requested builds and proofs
after a syntax failure, but does not run the executable. Diagnostic files such
as `build.log`, `run.log`, and `prove.log` retain command output for the phases
that create them.

<a id="recording-checking-outcomes"></a>

### Keeping a record of checking outcomes

An example can be replaced in the inventory while a check is running.
Saving that check's result must not attach an outcome for the earlier
example to the replacement. Checking therefore captures the starting
record and requires it to remain current when publishing the result.

**Diagram focus:** Capture the starting record and save the completed outcome.

```mermaid
flowchart LR
    select("Select records") --> prepare("Prepare check")
    prepare --> reuse{"Reuse result?"}
    reuse -->|No| run("Run checks")
    run --> save("Save result")
    reuse -->|Yes| confirm("Confirm saved result")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,reuse,run context
    class prepare,save,confirm code
```

For an example without a no-check declaration,
[check_block()](src/rst_code_example_pipeline/check_code_block.py) constructs
an [inventory.CheckSession](src/rst_code_example_pipeline/inventory.py)
before collecting tool versions and deciding whether to reuse an earlier
result. For example, the saved `Greeting_Demo` record can have the following
[Catalog.token()](src/rst_code_example_pipeline/catalog.py) mapping. Its paths
and digest labels match the inventory example:

```json
{
    "source": "/work/examples/simple_decl.rst",
    "generation": 1,
    "metadata_hash": "<block_info.json byte digest>",
    "fingerprint": "<extraction record fingerprint>"
}
```

The session captures the current catalog record's source, generation,
metadata-byte digest, and extraction record fingerprint.
[Catalog.token()](src/rst_code_example_pipeline/catalog.py) returns that
mapping: it describes which example the check started from. The session
constructor raises a conflict if the record is no longer current or metadata
bytes differ. It also compares a supplied or queued block's serialized fields
with the CodeBlock reconstructed from those same metadata bytes. When there is
no catalog, `CheckSession` skips this comparison. For no-check blocks,
`check_block()` returns before constructing a session.

[CheckSession.load()](src/rst_code_example_pipeline/inventory.py) reads the
saved checking result from the catalog. If there is no catalog, it reads
`block_checks.json`. The
saved result needs a valid timestamp for the whole check and every saved
phase. If any timestamp is missing or invalid, checking attempts fresh
checks. Filling in the current time would make an old check appear new. Other
[reuse requirements](#reusing-a-saved-result), including phase completeness
and logs, remain the checking function's responsibility. Catalog failures
propagate; they do not cause fallback to standalone result JSON.

After fresh checking,
[CheckSession.save()](src/rst_code_example_pipeline/inventory.py) keeps a record
of the completed phase names and calls
[Catalog.publish()](src/rst_code_example_pipeline/catalog.py). That method
compares the token captured at the start of the check with the token for the
current catalog record. It rereads the metadata bytes and validates the outcome,
time, and supplied checking fingerprint. The checking fingerprint can be `None`
if checking could not identify the inputs. The token separately uses the
extraction record fingerprint.

`Catalog.publish()` raises `ConflictError` when the record was removed or
replaced. For example, if extraction changes another example in the same
document while the check runs, the [document
generation](#saving-inventory-entries-and-their-generations) advances. The
checking token becomes stale even if the example being checked is identical. The
check can run, but its result cannot be published with that token.

In one transaction, the database saves the full result, including each
phase outcome, and updates the example's summary in the document's
inventory entry. If the transaction fails, neither change commits.

In the conflict example above, a query can still return a previous result
that the catalog retained for the unchanged example. If there was no saved
result, the query returns none for that path. Meanwhile, `build.log` and
`run.log` can contain output produced by the check that could not save its
result. The [per-example checking lock](#serializing-checks-of-one-example)
coordinates checks of the same directory. The separate
[extraction lock](#handling-extraction-failures) coordinates extractors.

A retry can reuse the previous catalog result if its inputs still match
and its required logs exist. Reuse checks that the log files exist and
does not compare their contents. Once extraction finishes, a check with
`--force` runs the requested phases again. If it runs and saves the result
successfully, its new result and logs come from the same check.

For reuse, the session checks that the result in memory has the same
values and types it had when loaded. It passes the exact original payload
to `Catalog.publish()` so omitted optional fields and recorded times are
preserved. Before saving, `Catalog.publish()` also checks that the
database still holds the result the session originally read. A newer or
deleted result causes a conflict. An unchanged payload stays in place
even if its summary needs a catalog update.

After successful checking, an example's inventory record can contain this
`check` mapping. This outcome and its Unix-second timestamp are illustrative;
`<checking input digest>` denotes the checking fingerprint, which differs
from the extraction-record fingerprint in the token above:

```json
{
    "check": {
        "status_ok": true,
        "fingerprint": "<checking input digest>",
        "timestamp": 1700000000.0,
        "last_successful": {
            "timestamp": 1700000000.0,
            "fingerprint": "<checking input digest>"
        }
    }
}
```

The descriptive `check` summary contains overall status, checking fingerprint,
and original timestamp in [Unix
seconds](https://docs.python.org/3/library/time.html#time.time). Its optional
`last_successful` mapping retains the time and fingerprint of the most recent
successful result; a later failure can retain that history. These summaries do
not authorize reuse. The [inventory.record_check()
helper](src/rst_code_example_pipeline/inventory.py) updates only such a summary.
Pipeline checking uses CheckSession to save the full result as well as its
summary.

After commit, the catalog writes changed JSON exports separately. Each
check can write `block_checks.json` beside the example. For parallel
checking, the parent refreshes `.rst_pipeline/inventory.json` in the build
directory after the workers finish. An inline check writes that export when
its summary changes. If an export fails, the command reports the error and
the committed catalog still contains the current result and summary. The
[export command](#recovering-catalog-storage-and-exports) can regenerate
both files from it. Source and log files are outside the transaction.

Suppose `test_output` contains a copy of the
[extracted Hello directory](#saved-results) with its source and project
files and `block_info.json`. The build directory has no catalog or
saved result for this example. This command checks the directory directly.

```sh
check-block test_output/projects/Hello/\
118ec30f455860e8e7e4cdaadec8550b/block_info.json
```

The session saves a fresh result as `block_checks.json` beside the
metadata. It also updates the inventory summary if a matching inventory
row is available. If a catalog appears during the standalone check, the
session reports a conflict when saving because it started without a
catalog token.

A later `check-code` run on the same build directory can discover the
example and
[initialize a missing catalog](#initializing-the-catalog-from-saved-files).

```sh
check-code --build-dir test_output
```

### Returning results and diagnostics

Parallel checks can finish in a different order from the selected records,
and each can produce diagnostics or fail unexpectedly. Workers return
their outcomes and captured output to the parent, which reports diagnostics
in a stable order and collects the failures for the overall command.

**Diagram focus:** Return each worker's outcome and report it in work order.

```mermaid
flowchart TB
    select("Select records") --> prepare("Prepare check")
    prepare --> reuse{"Reuse result?"}
    reuse -->|No| run("Run checks")
    run --> save("Save result")
    reuse -->|Yes| confirm("Confirm saved result")
    save --> return_result("Return result and buffered messages")
    confirm --> return_result
    return_result --> report("Parent reports outcomes in work order")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,prepare,reuse,run,save,confirm context
    class return_result,report code
```

A [CheckResult](src/rst_code_example_pipeline/workers.py) contains
`has_error`, `storage_error`, and the two captured streams. When checking
returns a failure result, the worker sets `has_error`. When the worker catches
an exception, SystemExit, or KeyboardInterrupt, it also sets `storage_error`.
Despite its name, that flag covers execution and interruption errors as well
as storage errors. The parent uses it to prevent selection refresh when the
attempt did not return an ordinary checking outcome.

The parent keeps a record of submission errors and examines each submitted
[Future](
https://docs.python.org/3/library/concurrent.futures.html#concurrent.futures.Future)
in work order. It may wait for an earlier task before printing a later task's
messages, even after the later worker has finished. Within one task, the parent
prints standard output before standard error. An error message can therefore
appear after output that the worker produced later.

If a submission fails, a worker cannot return a result, or the parent
cannot read it, the command reports an error and skips the final selection
refresh. Discovery errors and errors saving a result also prevent the
refresh. A worker can return an ordinary result reporting a failed build,
and the parent can still include that result in the refreshed selection.
Each task that checks an example saves or confirms its result before
the parent writes the selection. An active `ada-nocheck` example stays
selected when the file is refreshed. It returns before opening a
checking session, and its `check` field remains `null` if it has no
saved outcome.

If the parent process receives a `KeyboardInterrupt`, the exception
propagates to its caller. The process pool may wait for running tasks
before it shuts down. Completed catalog results and written files remain.

### Saved results

Checking saves overall and phase outcomes together with diagnostic logs so
they can be inspected and considered for reuse later. These results
describe one complete extracted example and are stored separately from its
`block_info.json` description.

**Diagram focus:** Read the saved outcome and phase logs.

```mermaid
flowchart LR
    select("Select records") --> prepare("Prepare check")
    prepare --> reuse{"Reuse result?"}
    reuse -->|No| run("Run checks")
    run --> save("Save result")
    reuse -->|Yes| confirm("Confirm saved result")
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class select,prepare,reuse,run context
    class save,confirm code
```

After successfully checking `first_steps.rst`, the
important files in the `Hello` example directory are:

```text
test_output/projects/Hello/118ec30f455860e8e7e4cdaadec8550b/
|-- hello.adb
|-- main.gpr
|-- main.adc
|-- block_info.json
|-- block_checks.json
|-- build.log
`-- run.log
```

The source and project files came from extraction. Checking adds
`block_checks.json` with phase outcomes, `build.log` with compiler output,
and `run.log` with program output. The example directory's name matches the
saved `accumulated_text_hash_short` below and identifies the complete
extracted example.
The result copies all four hash fields from the CodeBlock description:
`text_hash` and `text_hash_short` describe its own body; the accumulated pair
describes the complete inputs. Compiler messages vary with the toolchain;
the successful program's `run.log` contains:

```text
Hello
```

For this `Hello` example, a successful `block_checks.json` has the following
structure. This complete object was constructed to illustrate the format:
the timestamps, tool banners, commands,
and checking fingerprint are illustrative, rather than measured results from
a compiler run:

```json
{
    "text_hash": "b64a44bba069b4724e4a29769c9cbff4833a7a9ab5c20c3f8d54d5dc2c7dcdb662515df089bc4b64890aa9c1fa2e558b490a1caf6d55f2716896053d41f99b72",
    "text_hash_short": "2ac95659bea65632333f6a740d7ada36",
    "accumulated_text_hash": "5ce1067af404f8bdd2abdb49e179fd2fc8aa6b9aed2a5db90de6308a1b5e180328465b0ec67cb2953a6bafd402bdd8affba239e0a4ca7867a9e43bcc1eab3440",
    "accumulated_text_hash_short": "118ec30f455860e8e7e4cdaadec8550b",
    "timestamp": 1700000000.0,
    "status_ok": true,
    "fingerprint": "<checking input digest>",
    "diagnostics": [],
    "completed_checks": ["BUILD", "BUTTONS", "RUN", "SYNTAX"],
    "checks": {
        "SYNTAX": {
            "version": "<gcc version banner>",
            "status_ok": true,
            "logfile": null,
            "cmdline": null,
            "returncode": null,
            "timestamp": 1700000001.0
        },
        "BUILD": {
            "version": "<gnat version banner>",
            "status_ok": true,
            "logfile": "build.log",
            "cmdline": "<build command>",
            "returncode": 0,
            "timestamp": 1700000002.0
        },
        "RUN": {
            "version": null,
            "status_ok": true,
            "logfile": "run.log",
            "cmdline": "<program command>",
            "returncode": null,
            "timestamp": 1700000003.0
        },
        "BUTTONS": {
            "version": null,
            "status_ok": true,
            "logfile": null,
            "cmdline": null,
            "returncode": null,
            "timestamp": 1700000004.0
        }
    }
}
```

The top-level status describes the whole example, and `checks` groups the
individual phase results. For a fresh check, the top-level `timestamp`
is set when the checker creates the result, after probing tool versions
and before running phases. Each phase gets its own timestamp when its
result is created. The `before` filter in
[Querying raw saved results](#querying-raw-saved-results) uses the top-level
time. Here, `completed_checks` names exactly those four
phase entries. A phase can have `null` command, log, version, or return-code
fields when the checking function does not supply them. In this example,
the known build exit code is `0`; the other phase outcomes are described by
`status_ok` without inventing exit codes.

For Ada builds such as `Hello`, the checker runs `gprbuild` but takes
`BUILD.version` from the first line printed by `gnat --version`. A
[query for BUILD results](#querying-raw-saved-results) uses that saved
version string.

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

The result's `diagnostics` list keeps the checker messages, tool output
shown alongside errors, and compiler locations in the order they were
reported. Suppose you add two lines of prose above a failing block. When
the checker reports the saved error, it takes the line the compiler
reported in the generated file and adds it to the block's current
`line_start`, just as it would for a fresh error. The displayed location
moves down two lines and keeps the original column. It can differ from
the physical line in the ReST file if, for example, splitting removed a
`!main.c` filename marker from the source sent to the compiler.

The checker also saves messages that appear only with `--all-diagnostics`.
You can therefore request those messages when replaying a failure, even
if the earlier command used the default display. The build, run, and
proof logs stay in the example directory.

The pipeline uses [CheckSession](#keeping-a-record-of-checking-outcomes) to load
and save these objects through the catalog. Overall and phase timestamps use
[time.time()](https://docs.python.org/3/library/time.html#time.time), in seconds
since the Unix epoch; reuse preserves the original saved values.

[BlockCheck.from_json_file()](src/rst_code_example_pipeline/checks.py) and
[to_json_file()](src/rst_code_example_pipeline/checks.py) remain explicit
standalone JSON APIs. The loader restores phase objects and supplied fields,
returns `None` for a missing or nonregular file, and propagates decoding,
construction, and reading errors. The writer refreshes completed phase names and
writes directly to its JSON path. Changing an export with these methods leaves
the result stored in the catalog unchanged. For reuse, `CheckSession` requires
timestamps saved with the check and its individual phases. A timestamp filled in
by a constructor during loading cannot show when the check ran.

## Shared catalog storage

Extraction and checking can run at different times, but both need to know
which examples are current and which results belong to them. The shared
catalog stores the document inventory and checking outcomes together, so
either stage can validate its updates against the same saved state.

The following diagram shows how the catalog supports both processing stages.
Extraction saves the document inventory; checking saves outcomes for the
extracted records:

```mermaid
flowchart LR
    documents["ReST files"] --> extraction("Extraction")
    extraction --> examples["Example files"]
    examples --> checking("Checking")
    checking --> results["Results"]
    extraction -.- catalog[("Catalog")]
    catalog -.- checking
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class documents,extraction,examples,checking,results context
    class catalog store
```

The following diagram shows the steps the catalog takes when saving a source
or result update. It validates the current state, commits the transaction,
and then writes JSON exports for consumers:

```mermaid
flowchart LR
    read("Read saved state") --> validate("Validate update")
    validate --> commit("Commit update")
    commit --> export("Write JSON exports")
    read -.->|Export only| export
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class read,validate,commit,export code
```

In the diagram above, read-only queries use only the "Read saved state"
step. Regenerating exports from a valid catalog follows the dashed arrow
from "Read saved state" to "Write JSON exports" and does not commit a new
source or result update. Catalog transactions do not include source-file
changes or logs; those boundaries are explained in the subsections below.

### Storing the inventory and checking results in the catalog

The inventory describes documents and their extracted output; the catalog
stores those descriptions together with the full saved checking results.

**Diagram focus:** Read and update the state shared by extraction and checking.

```mermaid
flowchart LR
    read("Read saved state") --> validate("Validate update")
    validate --> commit("Commit update")
    commit --> export("Write JSON exports")
    read -.->|Export only| export
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class read,validate,commit,export code
```

The [Catalog class](src/rst_code_example_pipeline/catalog.py) manages this
storage in `.rst_pipeline/catalog.sqlite3` below the build root. It uses
[SQLite](https://www.sqlite.org/about.html), an embedded database stored in a
file. A checking result includes the overall outcome and the results of the
individual [checking phases](#saved-results). An inventory record can also
contain a summary of that outcome.

For the `simple_decl.rst` example, the important storage paths after extraction
are arranged in the following directory tree. The tree shows only
`block_info.json` inside the
example directory; its other files were shown under
[extracted files](#extracted-files). The cache file is present when the
block's extracted filenames and source contents were saved successfully:

```text
test_output/
|-- .rst_pipeline/
|   |-- extract.lock
|   |-- catalog.sqlite3
|   |-- inventory.json
|   `-- extraction/
|       `-- 234fd191462cded1c1aad00b26f07ab8ea91d009148b8d139267783708331496d81fe40af11511364069dc399776b1f4540e637d6ae1f0248749e6ec17a58372.json
`-- projects/
    `-- Greeting_Demo/
        `-- 627e9167b788d0aec02e1ec5fdd6eec2/
            `-- block_info.json
```

Follow `simple_decl.rst` down the two branches of the tree. Under
`.rst_pipeline/`, the database and its `inventory.json` export cover the
whole build directory. You can find the chapter's entry in the export
using the [source path shown earlier](#information-recorded-for-each-document).
The JSON file under `extraction/` whose name begins with `234fd191` holds
the two source files split from this block, `greeting.ads` and
`show_greeting.adb`. The [source extraction cache](#reusing-source-extraction)
keeps their names and contents together.

Now follow the branch under `projects/Greeting_Demo/`. The
`block_info.json` there describes the complete example that will be
checked. After checking, you can find its result in `block_checks.json`
and its logs beside that file, as shown under [saved results](#saved-results).

The three callers in the diagram below use the same database at
different points in the life of an example. During extraction,
[analyze_file()](src/rst_code_example_pipeline/extract_projects.py) uses
[Inventory](src/rst_code_example_pipeline/inventory.py) to update the
chapter's entry. During an individual check,
[check_block()](src/rst_code_example_pipeline/check_code_block.py) uses
[CheckSession](#keeping-a-record-of-checking-outcomes) to load and save
the example's result. When the selection covers a whole chapter,
[ChapterChecks](#reusing-a-complete-chapter) can use those results to
determine whether every example that requires checking has a reusable
outcome.

```mermaid
flowchart TB
    extraction("analyze_file()") --> inventory("Inventory")
    checking("check_block()") --> session("CheckSession")
    inventory -->|source entries| catalog("Catalog")
    session -->|checking results| catalog
    chapters("ChapterChecks") -->|chapter results and completion| catalog
    catalog --> database[("catalog.sqlite3")]
    catalog --> exports["inventory.json and block_checks.json"]
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a
    classDef database fill:#ecfdf5,stroke:#047857,color:#0f172a
    class extraction,inventory,checking,session,chapters,catalog code
    class database database
    class exports data
```

In the diagram above, the arrows show the calls through which extraction and
checking reach the catalog, followed by database storage and JSON export.
The green cylinder represents the database, which holds the recorded
descriptions and results. The blue rectangle represents the JSON exports;
extracted source files and diagnostic logs remain separate files.
Inventory manages source entries, and CheckSession
manages saved results; neither object runs the checking tools.

Once the database exists, pipeline operations use it as the authoritative saved
state. The commands also export `inventory.json` and `block_checks.json` for
consumers that read saved results and source descriptions as JSON. Those exports
do not override the database: editing an export does not update the catalog.
Before a catalog exists, Inventory can read the saved inventory JSON, as
described under [initializing the catalog from saved
files](#initializing-the-catalog-from-saved-files).

When we [added prose above `Hello`](#reusing-a-complete-chapter), we
compared the chapter's `evidence` and `inputs` across three runs. The
catalog keeps those two values in its `checked_sources` table. It
creates the table the first time it updates a chapter's
completion record. Even before a chapter has such a record, the checker
can reuse the individual results it has already saved. Each example's
`block_checks.json` shows its own result.

Keeping related information in one database lets the catalog save source entries
and associated result changes together. It also checks whether the state loaded
by a caller is still current before accepting an update. For example, if a
document is extracted again while an earlier check is running, a result for a
record that has been replaced must not be saved as a result for the replacement.
The [checking-outcome explanation](#keeping-a-record-of-checking-outcomes)
describes how CheckSession captures and compares that record identity.

#### Saving inventory entries and their generations

The catalog saves each document's inventory entry with a version number,
called its generation. An update checks the generation that was read
earlier before replacing that entry. This detects intervening changes to
the extraction data and prevents a caller from silently overwriting newer
records.

**Diagram focus:** Validate and commit a document inventory update.

```mermaid
flowchart LR
    read("Read saved state") --> validate("Validate update")
    validate --> commit("Commit update")
    commit --> export("Write JSON exports")
    read -.->|Export only| export
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class read context
    class validate,commit,export code
```

[Inventory.__init__()](src/rst_code_example_pipeline/inventory.py) accepts an
optional list of source names. With a catalog, it loads only those source
payloads and their generation numbers; `None` loads all and an empty list loads
no payloads.
[Inventory.source_names()](src/rst_code_example_pipeline/inventory.py) can list
known sources without loading every catalog payload. Extraction, selection
refresh, and incremental validation use these scoped reads. Without a catalog,
loading inventory JSON reads and validates the whole file before selecting the
requested entries. Construction alone initializes neither a missing database nor
its exports.

Each document's catalog entry has a positive integer generation. For
example, adding a block and extracting the document changes the source
hash and adds an example record, so the catalog advances the generation.
An update to `check` summaries alone keeps the same generation.
The catalog retains generation history after deleting a source, so
recreating that source assigns a later number even with identical content.
Deleted sources remain absent from normal queries and JSON exports.

[Inventory.save()](src/rst_code_example_pipeline/inventory.py) compares its
mutable entries with the snapshot loaded earlier and sends only changed or
deleted source entries to
[Catalog.apply()](src/rst_code_example_pipeline/catalog.py). That method checks
the loaded generations and source structure before committing. Saving changes to
one document preserves updates other callers made to other documents' entries. A
stale generation for a loaded source raises
[ConflictError](src/rst_code_example_pipeline/catalog.py) and requires reloading
before retrying.

Suppose two callers both load a record whose `check` is `null`.
The first saves a success summary with `status_ok: true` and timestamp
`1700000000.0`. The second attempts to save the same summary. The
catalog compares the second request and the current summary separately
against the original `null`. Both have changed, so the second save
reports a conflict even when their full values match. If the second
caller instead leaves `check` at `null` and only changes a source field
such as `source_hash`, the catalog can carry the first caller's summary
forward when the record fingerprint and metadata digest still match.

The database transaction covers source entries, current records, retained
cleanup information, and related result changes. After commit, the method
exports inventory JSON as a separate file replacement. An
[ExportError](src/rst_code_example_pipeline/catalog.py) means the database
update succeeded but export publication failed. A successful Inventory save
reloads its source snapshot; an error can leave the object needing reload.
Saving no changed entries to an existing catalog performs no write.

#### Updating one source and cleaning older output

Extracting a document again replaces its list of current examples and
identifies earlier output that is no longer needed. Saving the new list and
removing old directories are related operations: cleanup must preserve
paths still used by current examples and verify which source produced any
directory it removes.

The extractor writes the example files, updates the inventory, and then
writes the selection. If the database update fails, its transaction does
not undo files already written or restore directories already deleted.

**Diagram focus:** Validate the source update before committing and exporting
it.

```mermaid
flowchart LR
    read("Read saved state") --> validate("Validate update")
    validate --> commit("Commit update")
    commit --> export("Write JSON exports")
    read -.->|Export only| export
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class read context
    class validate,commit,export code
```

After writing the output for successfully extracted examples,
[analyze_file()](src/rst_code_example_pipeline/extract_projects.py) performs its
per-project directory cleanup for a full extraction, then calls
[Inventory.replace_source()](src/rst_code_example_pipeline/inventory.py) with
the original-byte digest and current record paths. The list includes
paths for examples written in this run. During targeted extraction
it also includes existing unselected examples whose files the extractor
verified. The method captures saved metadata and actual source/project file
digests. The `check` summary in the inventory entry stays at the same
path if both the record fingerprint and the block's splitting information
match. The full checking result in the catalog follows the record
fingerprint. If the fingerprint stays the same but splitting information
changes, the inventory clears the summary and the catalog keeps the full
result associated with the updated record.

For example, when extraction [repairs a client directory missing
`message.ads`](#updating-previously-extracted-examples), rebuilding it removes
the old `run.log` and `block_checks.json`. Once the expected source files are
restored, the record fingerprint can match the earlier fingerprint, so the
SQLite result can survive. The next check cannot reuse a saved successful run
without its required `run.log`. A fresh run writes the log and saves its new
result to the catalog, which exports the updated `block_checks.json`.

Inventory examines earlier current records and `retained_records` for this
source. Full updates can therefore reconcile output from removed or renamed
projects, including when no supported blocks remain. Targeted extraction
supplies all current paths named by `accumulated_text_hash_short` in its
successfully prepared projects, together with earlier paths that must be
preserved after a collision, a preparation error, or because their project
is outside the selection. Earlier
paths absent from both the current set and the preserved set can be removed.
The comparison is between saved and current paths, with no matching of old
and edited block positions.

Inventory calls [_prune_records()](src/rst_code_example_pipeline/inventory.py)
under the catalog writer lock, after the source and summary comparisons
succeed. These comparisons run even when the source payload is unchanged.
A catalog conflict stops this inventory cleanup.

For example, in
[Checks before deleting a directory](#checks-before-deleting-a-directory),
the restored client directory has no inventory entry. The extractor can
verify its restored files and delete it in the project scan before the
catalog update begins. Inventory cleanup has no row for that path.
If the catalog then reports a conflict, the restored directory stays
deleted. An obsolete directory waiting for the inventory callback, such
as one from a project removed entirely from the document, stays on disk.

The following timeline follows those two directories through the project
scan and the catalog transaction. It assumes the restored files pass the
project scan and the second directory passes the inventory cleanup
checks if reached.

```mermaid
flowchart TB
    scan("Project scan deletes the restored client directory")
    scan --> verify{"Do the catalog source and summary comparisons succeed?"}
    conflict["Catalog update fails. Removed project's directory stays on disk."]
    prune("Inventory cleanup deletes the removed project's directory")
    verify -->|No| conflict
    verify -->|Yes| prune
    prune --> commit("Commit the updated inventory to SQLite")
    commit --> export("Write the inventory JSON export")
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    class conflict data
    class scan,verify,prune,commit,export code
```

If the transaction fails after inventory cleanup has deleted the second
directory, both directories stay deleted. The database can roll back its
changes but cannot restore removed files.

Before removing an obsolete directory, the helper loads its actual
metadata and requires its source, project, `accumulated_text_hash`, and
`accumulated_text_hash_short` to match the earlier row. The
`accumulated_text_hash_short` field identifies the path, and
`accumulated_text_hash` identifies the complete example associated with that
record. Cleanup uses these saved values to identify the obsolete directory,
even if its extracted source files have been edited or deleted. Diagnostic
line numbers do not determine removal. The helper warns and keeps a directory
if its metadata identifies a different source, project, or accumulated
digest from the inventory entry. Paths resolving to a current or protected
directory are preserved. An already
absent directory needs no removal. If the directory still exists but
`_prune_records()` cannot read its metadata, inventory cleanup fails.
It needs that description to verify that this document produced the
example. A completed full replacement needs no retained rows
unless protected paths still require their earlier cleanup information.

For a targeted update, intact existing unselected examples verified by the
extractor are captured as current records. A protected example that was already
current can stay current if the document and its saved metadata are unchanged.
For that retention check, the inventory compares the metadata bytes without
rereading the example's source files. Other protected earlier paths remain only
as `retained_records`, with the source, project, both accumulated digests,
and line bounds for the earlier diagnostic location. The catalog keeps
these rows so it can still clean up the old files. For example, a row
can carry the verified filename-to-digest pairs in `effective_sources`
that [cleanup uses for `latest/`](#full-extraction). It omits the block
text, splitting provenance, and checking summary. The example directory
is still on disk, but the checker passes it over because the catalog
lists it only in `retained_records`. The selection for this run lists
just the selected examples the extractor wrote.

For API callers, `replace_source(partial=True)` without a complete
`current_references` set preserves earlier paths without pruning them. The
targeted extraction workflow supplies that set only after successful
full-project preparation.

If `_prune_records()` raises an error while removing an obsolete
directory, the catalog transaction aborts. Any directories already
removed stay deleted.

- For a document already in the inventory, `replace_source()` restores
  the earlier entry in memory.
- For a document with no previous entry, `replace_source()` can save an
  incomplete catalog entry describing the paths of earlier output it
  found. A later cleanup can use those paths to find the leftover
  directories.

If saving that incomplete entry fails, the error propagates. Catalog
conflicts and errors exporting committed state do not trigger this
recovery.

[Inventory.remove_source()](src/rst_code_example_pipeline/inventory.py) uses the
same guarded callback for absent sources selected by an incremental run. It
removes the persistent entry only after matching output has been pruned. If
cleanup raises OSError, ValueError, or TypeError, remove_source() attempts to
invalidate the source after the failed transaction ends. If another
writer deletes and recreates the entry, the recreated entry has a later
generation. A caller still holding the earlier generation must reload.

If an exception or `SystemExit` escapes document processing,
`analyze_file()` attempts
[Inventory.invalidate_source()](src/rst_code_example_pipeline/inventory.py).
This marks the document incomplete and its input hash unknown. It clears
the current examples while keeping the information needed for cleanup.
Initial inventory loading precedes this handler.

If invalidation raises `OSError`, `ValueError`, or `TypeError`, the
wrapper reports it and re-raises the original processing error. Other
invalidation errors can propagate in its place. If invalidation fails
before committing, the earlier catalog entry can still appear current.
Checking validates that entry against the files it opens. Neither an
invalidation failure nor a later JSON export failure restores files or
an earlier selection.

Cache records and checking summaries also have separate saves. The
[block recovery rules](#handling-extraction-failures) describe when
extraction restores accumulated sources after an individual block fails.

<a id="adopting-older-output"></a>

#### Initializing the catalog from saved files

A build directory can contain extracted examples and their saved checking
results without a catalog. Before checking records in that directory,
[check_projects.get_projects()](src/rst_code_example_pipeline/check_projects.py)
can discover those files and initialize the catalog. This gives subsequent
operations a common record of which source documents produced the examples
and which checking results are available.

**Diagram focus:** Create catalog entries from saved example descriptions and
results.

```mermaid
flowchart LR
    read("Read saved state") --> validate("Validate update")
    validate --> commit("Commit update")
    commit --> export("Write JSON exports")
    read -.->|Export only| export
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class read,validate,commit,export code
```

Without a catalog, [Inventory](src/rst_code_example_pipeline/inventory.py) can
also load `.rst_pipeline/inventory.json` using the [inventory JSON
format](#information-recorded-for-each-document) shown above. Its top-level
`schema` field must contain the integer `1`, and its `sources` entries must pass
[validate_sources()](src/rst_code_example_pipeline/inventory.py). The first
actual save can initialize a catalog from these entries and readable
`block_info.json` files. Metadata for a source absent from the inventory
produces an incomplete entry: discovering its files does not establish that the
entire source document was extracted successfully. Paths retained only for
cleanup are not promoted to current records.

Discovery saves a diagnostic for unreadable or malformed metadata. Later
checks report it when they include that path in their discovery scope.
Deleting the old file or directory leaves the diagnostic in the catalog.
A valid record saved at the same path clears it. For a permanently removed
example, checking outside that path's scope can proceed. There is no
command to clear the diagnostic on its own. A full check can start with
a fresh build directory and the examples extracted from the current
documents.

To import an existing `block_checks.json`, initialization compares the
current `block_info.json` bytes with the metadata digest in the inventory
or the newly captured record. It also validates the result JSON's
structure. An old but well-formed result file copied beside newer metadata
can pass those import checks. Invalid result data produces a warning and
is excluded. Initialization preserves recorded fields and times.

Before [reusing the result](#reusing-a-saved-result), checking compares the
saved checking fingerprint with the fingerprint for the current files,
settings, and tools. It also verifies timestamps, required phase data,
and referenced logs.

If there is no catalog, opening an Inventory, making a read-only query,
or supplying an empty `records` selection does not create one. Checking creates
a catalog from saved files only when discovery finds at least one current
record or a discovery error. A first-use save can commit this initial
catalog before a later requested update fails.

Once a catalog exists, storage and validation errors fail the operation.
The commands do not replace it with inventory or result JSON. Export files
may be absent, stale, or malformed without becoming authoritative, but their
paths must still be valid for the operations that use them.

### Querying raw saved results

Saved checking outcomes can be inspected without running the tools again.
Queries let a caller find recorded failures, results for particular phases
or versions, and records lacking a requested phase/version pair. They report
what was saved; deciding whether a result can be reused remains a separate
checking operation.

**Diagram focus:** Read stored evidence without running tools or writing
results.

```mermaid
flowchart LR
    read("Read saved state") --> validate("Validate update")
    validate --> commit("Commit update")
    commit --> export("Write JSON exports")
    read -.->|Export only| export
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class validate,commit,export context
    class read code
```

[Catalog.query_results()](src/rst_code_example_pipeline/catalog.py) returns
reference/result pairs. Each pair includes the saved result with its original
timestamps and recorded phases. `status_ok` filters the overall outcome. If you
supply both `phase` and `version`, the same saved step must have that name and
version. A failed step can match. `before` includes results strictly older than
the given overall timestamp and results with unknown times. `None` leaves a
filter unrestricted.

[Catalog.unverified()](src/rst_code_example_pipeline/catalog.py) lists
current examples for which no saved phase matches both the phase name
and the version the caller requested. For example,
suppose two examples have a `PROVE` entry with version `"GNATprove 12.1"`.
One passed, one failed, and a third example never ran proof. All other
recorded phases passed. `unverified("PROVE", "GNATprove 12.1")` returns the
third example. `query_results(phase="PROVE", version="GNATprove 12.1",
status_ok=False)` returns the example with the failed proof.

This read-only query opens the catalog under `test_output` and prints
the relative `block_info.json` path of each current example with no
recorded proof attempt for the requested version.

```python
from rst_code_example_pipeline.catalog import Catalog

catalog = Catalog("test_output")
for reference in catalog.unverified("PROVE", "GNATprove 12.1"):
    print(reference)
```

If an example's build failed but its proof passed with that same version,
the query would also return that example. The overall status is false,
and the requested proof entry exists. The following excerpt shows
its reference and proof outcome. The reference identifies the example's
`block_info.json` relative to the build directory.

```json
{
    "reference": "projects/Proof_Demo/<example-hash>/block_info.json",
    "result": {
        "status_ok": false,
        "checks": {
            "PROVE": {"version": "GNATprove 12.1", "status_ok": true}
        }
    }
}
```

A saved phase entry shows that the phase was recorded for that version.
It counts for that purpose even if the phase failed. Read the recorded
outcome to determine whether the example behaved as expected.

Source, project, and reference keys use [filesystem
encoding](https://docs.python.org/3/library/os.html#os.fsencode). Results are
serialized as JSON, then decoded before their query fields are stored. Use the
decoded strings from the returned result as filters, such as
`pair["result"]["checks"]["PROVE"]["version"]` for the prover version. If the
JSON represents a character with two surrogate escapes such as `\ud834\udd1e`,
pass the decoded value returned by the query. The escape sequences are part of
the JSON spelling. Result string fields use [UTF-8 with
surrogatepass](https://docs.python.org/3/library/codecs.html#error-handlers),
separately from filesystem keys. Saved discovery messages retain their original
string values with that same UTF-8 error handler.

### Recovering catalog storage and exports

A save can commit valid catalog data and then fail while writing its JSON
exports, leaving those files missing or outdated. Recovery must first
establish whether the database can be read and validated. When it is valid,
the exports can be regenerated from its saved data without extracting or
checking the examples again.

**Diagram focus:** Read valid catalog state and regenerate its JSON exports.

```mermaid
flowchart LR
    read("Read saved state") --> validate("Validate update")
    validate --> commit("Commit update")
    commit --> export("Write JSON exports")
    read -.->|Export only| export
    classDef context fill:#f8fafc,stroke:#94a3b8,color:#475569
    classDef data fill:#eff6ff,stroke:#1d4ed8,color:#0f172a,stroke-width:3px
    classDef code fill:#fff7ed,stroke:#9a3412,color:#0f172a,stroke-width:3px
    classDef store fill:#ecfdf5,stroke:#047857,color:#0f172a,stroke-width:3px
    class validate,commit context
    class read,export code
```

The catalog identifies its database layout by storing the integer `1` as the
SQLite [user_version](src/rst_code_example_pipeline/catalog.py) value. It checks
that value and the expected table columns when opening connections. This value
identifies the database layout independently of the inventory JSON's `schema`
field. [Inventory](src/rst_code_example_pipeline/inventory.py) validates loaded
source entries. [Catalog.records()](src/rst_code_example_pipeline/catalog.py)
validates retrieved record rows.
[Catalog.result()](src/rst_code_example_pipeline/catalog.py) and
[Catalog.query_results()](src/rst_code_example_pipeline/catalog.py) validate raw
result fields. A direct
[Catalog.sources()](src/rst_code_example_pipeline/catalog.py) call decodes
stored JSON without validating the source-entry fields. These checks can detect
invalid schema and payloads.

If the database file is missing, a save can create it.
[Initialization from saved files](#initializing-the-catalog-from-saved-files)
during checking requires at least one current record or discovery error.
If an existing database fails validation, the command reports the error
and stops. It cannot continue by reading `inventory.json` or
`block_checks.json`.

Local catalog writers share an [advisory flock
lock](https://docs.python.org/3/library/fcntl.html#fcntl.flock). The default
wait is one second. A parallel worker can wait up to five seconds to save its
result while other workers finish their writes. [SQLite's busy
timeout](https://www.sqlite.org/c3ref/busy_timeout.html) controls how long a
connection waits for a database lock. It is also five seconds for workers
accessing the build directory's catalog during parallel checking. The default
SQLite wait is one second.

If a parallel worker still encounters a catalog lock error, it reports the
error and retries the affected catalog operation up to five times. It waits
five seconds before the first retry and doubles the wait for each subsequent
retry. Before waiting, it closes the connection and releases any catalog writer
lock. When saving a result, it uses the same result on each retry. A lock error
on the last attempt fails the check.

During initialization, Catalog selects [DELETE
journaling](https://www.sqlite.org/pragma.html#pragma_journal_mode): SQLite
keeps a record of original database pages in a rollback journal so it can undo
an interrupted transaction, then deletes the journal on commit. With [FULL
synchronization](https://www.sqlite.org/pragma.html#pragma_synchronous), SQLite
requests that the operating system flush data at critical points before
completing the transaction. These requests depend on the operating system and
storage; they do not extend the transaction to source files or JSON exports. The
separate lock waits are not an overall operation deadline, and the writer lock
does not cover compiler execution.

A source or result transaction commits before exports are written. To
rewrite inventory and result JSON from an existing valid catalog, run the
following command from the directory containing `test_output`:

```sh
python3 -m rst_code_example_pipeline.catalog --build-dir test_output --export
```

The command preserves raw results and times, writes no source files,
metadata, or logs, and does not rerun tools. An error can leave some exports
already regenerated. If the catalog is missing, the export command fails
before creating state files or rewriting saved JSON.

An interrupted writer can leave a [hot rollback
journal](https://www.sqlite.org/lockingv3.html#hot_journals). The catalog's
read-only open can then report [SQLITE_READONLY_ROLLBACK](
https://www.sqlite.org/rescode.html#readonly_rollback) because recovery needs a
writable connection. Stop pipeline writers and keep the database and journal in
place. The [recovery script](tools/recover-catalog.py) opens the existing
catalog with write access so SQLite can roll back the interrupted
transaction. It checks the recovered database before regenerating its JSON
exports. The example runs from the package directory with the package
installed in the active environment.

```sh
python3 tools/recover-catalog.py --build-dir test_output
```

The script requires SQLite's
[integrity_check](https://www.sqlite.org/pragma.html#pragma_integrity_check)
to return `ok` before it regenerates exports. If the check reports an error,
the recovery table shows how to proceed with a backup or a fresh build.

Use the condition reported by the command to decide which recovery path
applies:

| Condition | Recovery | Earlier results |
| --- | --- | --- |
| `--export` reports a missing database, but example files still exist. | Run `check-code --build-dir test_output` to [initialize from saved files](#initializing-the-catalog-from-saved-files). | Initialization can import valid `block_checks.json` files. Checking then decides whether to reuse them. |
| A database update committed, but writing a JSON export failed. | After resolving the filesystem error, rerun `--export`. | The committed results remain in SQLite. |
| An interrupted transaction left a hot journal. | Keep the database and journal together and run `recover-catalog.py`. | SQLite rolls back the interrupted transaction. Earlier committed results can survive. |
| The existing database fails validation. | Restore a known-good backup of the build state or extract and check in a fresh build directory. | A usable backup can provide saved results. A fresh extraction and check produce new results. |

Restoring only `catalog.sqlite3` recovers the inventory and the results
stored in that backup. To reuse a result, checking still needs the
matching `block_info.json`, the source and generated project files for
the current inputs, and any logs referenced by the result. For a saved
successful run, that includes `run.log`. Regenerating the JSON exports
cannot recreate those inputs or logs.

## Source extraction cache reference

The [source extraction cache](#reusing-source-extraction) stores the
filenames and contents produced by splitting a single block. The following
example shows what can be reused when an earlier package declaration changes
and gives the corresponding cache entry and validation rules.

### Reusing the message example

Earlier, in [Updating previously extracted
examples](#updating-previously-extracted-examples), we changed the first
declaration in `message_versions.rst` from `"First"` to `"Updated"`.
That edit gave the first client a new example directory. Some of the
files the extractor needed for that directory were already in its cache.
We can follow those files through the same edit.

Start by extracting the [original four
blocks](#repeating-a-client-after-changing-the-package) into `test_output`
and keep that directory. That run lets the extractor save one cache entry
for each package declaration. It can also save the procedure that appears
in both client blocks. Make the same edit to the first declaration as
before. Here is the document after the edit.

```rst
Two versions of a message
=========================

.. code:: ada compile_button project=Messages

    package Message is
       Text : constant String := "Updated";
    end Message;

The first client uses the first declaration.

.. code:: ada run_button project=Messages

    with Ada.Text_IO;
    with Message;

    procedure Print_Message is
    begin
       Ada.Text_IO.Put_Line (Message.Text);
    end Print_Message;

The client prints the text from the preceding declaration.

.. code:: ada compile_button project=Messages

    package Message is
       Text : constant String := "Second";
    end Message;

The client text is repeated without changes.

.. code:: ada run_button project=Messages

    with Ada.Text_IO;
    with Message;

    procedure Print_Message is
    begin
       Ada.Text_IO.Put_Line (Message.Text);
    end Print_Message;

Each client must use the declaration that precedes it.
```

Now look at the two client blocks. Both still contain exactly the same
`Print_Message` procedure. The difference is in the `message.ads` file
beside each copy of the procedure. The extractor gives each client the
declaration that precedes it in the chapter. For the first client, the
second code block, that declaration now says `"Updated"`. For the last
client, the fourth block, it still says `"Second"`.

From the directory containing the edited document, run extraction twice
using the build directory you kept, then check the examples.

```sh
extract-code --build-dir test_output message_versions.rst
extract-code --build-dir test_output message_versions.rst
check-code --build-dir test_output
```

After checking, open `run.log` in each client's directory. The first
client printed `Updated` and the last printed `Second`. On the first
extraction after the edit, the extractor could already load
`print_message.adb` from the cache for both clients. It could also load
the version of `message.ads` containing `"Second"`. If the version
containing `"Updated"` was missing, the extractor had to split just that
declaration. By the second extraction, it could reuse splitting results
for all four blocks. It still assembled the complete examples on each run.

To find the cache entry shared by the two client blocks, look for `key`
inside the `extraction` object in each client's `block_info.json`. When
the splitting inputs stay the same between runs, the key identifies the
[same cache file](#loading-and-validating-a-cache-entry). Fresh splitting
also gives the same key for the same inputs. To tell which happened on a
particular run, a caller can inspect `reused` on the object returned by
`SourceCache.prepare()`. The command does not save that flag.

The cache can still contain the original `"First"` declaration even
though neither client uses it now. After extracting both versions of
the document, the four cache entries for this example can sit side by
side in the build directory.

```text
test_output/.rst_pipeline/extraction/
|-- 44ba6d37423fef39b9a460a94d1d2d7b42b7e428480674ba4a3ba8879a3fa1d0916bb647266be962e72b18ff8b7952ed9933afdc4eb01ebf6882ee4f11ea99f3.json
|-- fcef53b66e352c1188f1d7180c2ec3d9011c36710154c6b8c014cd8a5aeb764c699ca337ca5e9ca24c6e21f6ae256092e3117be6f57a48c6bb6a6f149f5e2649.json
|-- f1cd020da9445dc95092a07e0817a58e5341ad79215aa62c1c998305b359529e329c7cfd61ea32bca5cff0c167930d5d24cb3f86849d6c8332e5ee26e5685a25.json
`-- 881443f4902d84139a5322941d9e5a95290aef7e16e5845b0914309a6edd3c52684b804891753c64c1ea609e948411d07445abdd1827c82a4aa78dfdc3f98b7b.json
```

The first three files above hold the `"First"`, `"Second"`, and
`"Updated"` versions of `message.ads`, in that order. The fourth file,
whose name begins with `881443f4`, holds `print_message.adb`. The
extractor can read that procedure from the same file for both clients.
Let's open it and see exactly what they share.

### Loading and validating a cache entry

The filename below is the splitting key for the shared client, followed
by `.json`. Keep that filename in view as you read the cache entry.

```text
test_output/.rst_pipeline/extraction/
`-- 881443f4902d84139a5322941d9e5a95290aef7e16e5845b0914309a6edd3c52684b804891753c64c1ea609e948411d07445abdd1827c82a4aa78dfdc3f98b7b.json
```

Here is what the extractor saved when it split the client with
GNATCHOP 16.1.0. You can already see the filename, without `.json`,
in the `key` field. The excerpt omits the `revision` and `configuration`
mappings from `inputs`. Both also contributed to the key.

```json
{
    "schema": 1,
    "key": "881443f4902d84139a5322941d9e5a95290aef7e16e5845b0914309a6edd3c52684b804891753c64c1ea609e948411d07445abdd1827c82a4aa78dfdc3f98b7b",
    "inputs": {
        "schema": 1,
        "text_hash": "ed837604a54aca3c20d3cac003b961e3af665f69f55c5720103f3d463637ca2e83ee545a68dce69bb55f6a43eb66c0d76153b88675fd440ead3439d1c6ff91f4",
        "language": "ada",
        "manual_chop": false,
        "compiler_switches": ["-gnata"],
        "configuration_pragmas": {},
        "gnat_selection": ["default", "16.1.0-1"],
        "tool": {
            "path": "/opt/ada/gnat/16.1.0-1/bin/gnatchop",
            "version": "GNATCHOP 16.1.0"
        }
    },
    "sources": [
        {
            "name": "print_message.adb",
            "content": "with Ada.Text_IO;\nwith Message;\n\nprocedure Print_Message is\nbegin\n   Ada.Text_IO.Put_Line (Message.Text);\nend Print_Message;",
            "content_hash": "c9ae1f2fe6359da46d67f7732c2cdb2491fd365d7834b76020063ce0aaaa4bce3de5af474233e40ace6902d796b33ef2e149a771fde859c8bebf1f86f6e54b91"
        }
    ]
}
```

Look at the single entry in `sources`. It gives the filename
`print_message.adb` and the contents of the procedure. The `message.ads`
that determines what the client prints comes from the preceding package
block. The extractor adds that file later, when it assembles the complete
example.

There is one small difference between the block text and the cached
source that is easy to miss here. The parsed block body has a newline
after `end Print_Message;`. The cached `content` ends at the semicolon.
That final newline is why `text_hash` in `inputs` and `content_hash` in
the source entry describe different bytes.

You can follow the same key back from either client. For the last client,
open `block_info.json` in
`test_output/projects/Messages/2b15bdec61fb4a59827edeac72c29312/`.
The excerpt below shows where to look. It leaves out the `inputs` mapping
and the other fields so you can compare the key with the one above.

```json
{
    "extraction": {
        "key": "881443f4902d84139a5322941d9e5a95290aef7e16e5845b0914309a6edd3c52684b804891753c64c1ea609e948411d07445abdd1827c82a4aa78dfdc3f98b7b"
    }
}
```

Compare the `key` inside this client's `extraction` object with the
top-level `key` in the cache entry above. Both contain the value beginning
with `881443f4`. The extractor saves the full splitting inputs alongside
that key in each client's `block_info.json`. To find the actual contents of
`print_message.adb`, follow the key to its JSON file in
`.rst_pipeline/extraction/`.

The concrete key shown above depends on the full splitting inputs. A
different toolchain installation or package revision can therefore produce
a different key for the same client text.

Finding the cache file only identifies a candidate for reuse.
[SourceCache.prepare()](src/rst_code_example_pipeline/extraction_cache.py)
validates it before loading any source contents:

- The top-level `schema` must be the integer `1`.
- The saved `inputs` must match the current splitting inputs. The saved
  `key` must match the computed key and the value recalculated from the
  saved inputs.
- The `sources` list must be nonempty. Each entry must have a basename
  ending in `.adb`, `.ads`, `.c`, or `.h`, text contents, and a `content_hash`
  matching those contents.

If the cache file is absent, the extractor splits the block. If the file
cannot be read or fails validation, the extractor warns and splits the
block again. If the splitter is available but its identity cannot be
determined, the extractor also tries fresh splitting without reuse. A cache
directory that resolves outside the build root disables cache reads and
writes.

Compiler-based Ada splitting requires a working `gnatchop`. If the
executable is missing, the extractor cannot set up that tool environment
and extraction of the block fails. A saved entry does not replace the
tool used to identify the inputs.
