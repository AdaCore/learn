# Toolchain update runbook

This runbook gives an AI session the exact, ordered steps for one GNAT
toolchain update comparison. Follow the commands and decision rules
literally, filling in the confirmed DUT versions. A human can also
follow the same procedure. The reasoning behind each step is in
[README.md](README.md) and [PROCESS.md](PROCESS.md).

REF is the current toolchain setup, including any pins. DUT is the set
of toolchain versions selected for testing.

The goal is to adopt DUT and remove obsolete toolchain requirements.
Changing the defaults alone does not complete the update:

- Fix code examples where practical while preserving what they teach.
- Remove unnecessary version pins.
- Retain an older version only when a code example still needs it.

[Steps 11–12](#11-toolchain-configuration-pruning) remove unused
versions from the configuration and, after approval, from the VM.

## Execution requirements

Run the toolchain commands in a login shell on the **epub VM**, which
has `gnat`, `gnatprove`, and `gprbuild`. Of those tools, the web VM
provides only `gnat`. The steps below identify the review and Git
commands to run on the host.

`VM_WORK_DIR` names the VM directory containing the synced `frontend/`
and `content/` directories. Define it once using the current layout in
[Vagrantfile](../../../Vagrantfile), then activate the venv and change to
that directory:

```bash
export VM_WORK_DIR=/vagrant

source "$VM_WORK_DIR/venv/bin/activate"

cd "$VM_WORK_DIR"
```

Use `$VM_WORK_DIR` only for VM commands. Host commands use the host
checkout. Relative paths start from the appropriate working directory
unless stated otherwise. `TC=frontend/vm/toolchain_update` is used as
shorthand. Run shell scripts with `bash <script>` so they do not depend
on executable permissions.

Before starting the comparison:

- Record the source revision and starting state of `content/` and
  `toolchain.ini`, including any existing local edits.
    - The snapshots in [step 0](#0-run-setup) preserve that state for
      comparison and recovery.
- Keep the source files and toolchain selection unchanged by other
  operations while the comparison and checks are running.

Stop on a failed command unless the step explicitly describes that
failure as data.

- The run script's exit status and the recorded make exit status have
  different meanings.
- If a command fails or the session is interrupted during or after
  [step 2](#2-removal-of-version-pins), follow [Recovery](#recovery)
  before restarting.
    - The steps are not safe to repeat indiscriminately.

## 0. Run setup

**Goal**: Agree on DUT versions and save the starting state needed for
comparison and recovery.

```bash
TC=frontend/vm/toolchain_update

INI=frontend/python/rst_code_example_pipeline/src/rst_code_example_pipeline/data/toolchain.ini

export LEARN_VM_CACHE_GNAT=/vagrant_cache/gnat   # the shared download cache, as in the Vagrantfile

LEARN_VM_TOOLCHAIN_ROOT=$(crudini --get "$INI" toolchain_path root)
export LEARN_VM_TOOLCHAIN_ROOT
```

### Version selection

The version check proposes DUT versions for the user to confirm. List
what is available:

```bash
python3 $TC/toolchain_update_check_versions.py --toolchain-ini "$INI"
```

- **Release lookup.** The [version script](toolchain_update_check_versions.py)
  needs network access and requests all release pages without GitHub
  authentication.
    - It excludes drafts, pre-releases, release candidates, snapshots,
      and releases without an `x86_64-linux` build. See
      [Checking for a newer version](PROCESS.md#checking-for-a-newer-version).
    - If a request fails, resolve the network or rate limit error before
      selecting versions.
- **Listed versions.** A `*` means the version appears in `[toolchains]`.
    - That marker does not verify installation on this VM. Complete
      [DUT installation](#dut-installation) even for listed versions.

Confirm the proposal (normally the latest stable release of each tool)
with the user, or substitute a specific version they named. Then record
both REF (whatever `toolchain.ini` already says) and DUT (the confirmed
versions):

```bash
REF_GNAT=$(crudini --get "$INI" default_version gnat)

REF_GNATPROVE=$(crudini --get "$INI" default_version gnatprove)

REF_GPRBUILD=$(crudini --get "$INI" default_version gprbuild)

DUT_GNAT=<confirmed gnat version>

DUT_GNATPROVE=<confirmed gnatprove version>

DUT_GPRBUILD=<confirmed gprbuild version>

mkdir -p "$TC/.runs"

RUN_DIR=$(mktemp -d "$TC/.runs/$(date +%Y-%m-%d_%H%M%S).XXXXXX")

printf 'RUN_DIR=%s\n' "$RUN_DIR"

declare -p VM_WORK_DIR TC INI REF_GNAT REF_GNATPROVE REF_GPRBUILD \
  DUT_GNAT DUT_GNATPROVE DUT_GPRBUILD RUN_DIR \
  LEARN_VM_TOOLCHAIN_ROOT > "$RUN_DIR/environment.sh"

tar -czf "$RUN_DIR/before.tar.gz" content "$INI"

find content -type f -name '*.rst' -print0 | sort -z | \
  xargs -0 sha256sum > "$RUN_DIR/before.sha256"

sha256sum "$INI" >> "$RUN_DIR/before.sha256"
```

### Run records and saved environment

The saved files preserve the starting state and the versions selected
for this run. Keep the printed or recorded `RUN_DIR` path with the
session notes.

Each run needs a fresh directory: reusing one can mix old code examples,
decisions, manifests and line shifts with a new comparison. The archive
preserves the starting content and configuration, including recovery
information that could be missing from a partially written unpin
manifest.

In a new VM shell, restore the run's environment:

- Set `VM_WORK_DIR` as defined in
  [Execution requirements](#execution-requirements).
- Activate the venv at `$VM_WORK_DIR/venv`.
- Return to `$VM_WORK_DIR`.
- Source that run's `environment.sh`.
    - Do not re-read the REF versions from a provisionally changed
      `.ini`.
- Repeat the cache export from [run setup](#0-run-setup).

Keep the run's output inside a synced path so that the host review tools
can read it:

- `RUN_DIR` lives in `frontend/vm/toolchain_update/.runs/`, which the
  folder's `.gitignore` excludes from Git.
- Vagrant disables syncing the repository root and maps the source
  folders `./frontend` and `./content` separately. It also mounts the
  download caches. See [Vagrantfile](../../../Vagrantfile).
- Keep review output under `frontend/` so the host review tools can
  open it. Those tools translate the VM paths for `frontend/` and
  `content/`. See [Host GUI](#host-gui).

### DUT installation

The confirmed tool versions must be installed before
[step 3](#3-dut-activation):

```bash
bash $TC/../vm_cache_gnat_install.sh gnat "$DUT_GNAT"

bash $TC/../vm_cache_gnat_install.sh gnatprove "$DUT_GNATPROVE"

bash $TC/../vm_cache_gnat_install.sh gprbuild "$DUT_GPRBUILD"
```

The [installer](../vm_cache_gnat_install.sh) handles each tool version
separately.

- It leaves an already installed version in place.
- For a version that needs installing, it performs two steps.
    - It downloads and verifies the release archive in the shared cache
      using the [fetch script](../vm_cache_gnat_fetch.sh).
    - It extracts the archive on the VM's disk next to the destination.
      This keeps temporary extraction out of the shared folder and the
      VM's small, quota-limited `/tmp`.

The setup command sets `LEARN_VM_TOOLCHAIN_ROOT` from the
`[toolchain_path]` section of `toolchain.ini`. It is normally `/opt/ada`.

## 1. REF test run

**Goal**: Record the behavior of the published code examples with their
existing pins.

### Running the REF suite

The REF run uses the defaults and pins in the starting configuration.

> **Warning**
>
> The run removes all of `frontend/dist/`, including any local website
> build. Preserve any output you still need before running it.

```bash
bash $TC/toolchain_update_run.sh ref --run-dir "$RUN_DIR"
```

The [run script](toolchain_update_run.sh) invokes
`make -k HIDDEN_BOOKS="" HIDDEN_CONTENTS="" cleanall test_all_content`
from `frontend/`. The `test_all_content` target includes published and
hidden courses.

- **Coverage.** Clearing `HIDDEN_CONTENTS` includes individually hidden
  chapters within published courses. See
  [how comparison classifies hidden content](#comparison-records).
- **Progress and output.** With `make -k`, a failed course does not stop
  testing the other courses.
    - Follow progress in the terminal or in `$RUN_DIR/ref.make.log`.
    - After the run, the script saves make's exit status and moves
      `dist/test_output` to `$RUN_DIR/ref/`.

### Preflight and run records

The [preflight check](toolchain_update_preflight.py) verifies all three
tools before make starts. Resolve any reported problems before rerunning.

- **Installation and default link.** Each configured default link must
  resolve to the installed version named in `[default_version]`.
    - Install a missing version using the commands in
      [DUT installation](#dut-installation) with the intended version.
    - Correct an incorrect default link using the
      [default-setting command](#3-dut-activation) with the intended REF
      or DUT versions.
- **Selected link.** Preflight rejects a leftover `selected/<tool>`
  link because the VM's `PATH` lists it before the default links.
    - Confirm that no other checker is using the link before
      investigating it.
- **Executable on `PATH`.** The executable must resolve inside the
  expected installation directory.
    - The check also saves the executable's `--version` output.

The detailed findings are saved in `$RUN_DIR/ref.toolchain.yaml`.
`ref.run.yaml` saves the tool versions, start and finish times, make's
exit status, and output location. DUT produces the corresponding `dut`
files in [step 4](#4-dut-test-run).

Inspect `ref.run.yaml` and `ref.make.log` before unpinning. A zero exit
from the wrapper does not mean make passed.

- Explain and record every REF failure before continuing.
- An infrastructure failure or an unexplained missing course invalidates
  the baseline.
- If an existing content failure is accepted as part of the baseline,
  record its exact file, block, and failed checks so that it can be
  distinguished from a new failure.

## 2. Removal of version pins

**Goal**: Let the DUT run use the selected versions for every code example
while preserving pins for restoration.

```bash
python3 $TC/toolchain_update_unpin.py \
  --content-dir content \
  --manifest "$RUN_DIR/unpin_manifest.yaml"
```

The [unpin script](toolchain_update_unpin.py) saves each affected file,
directive line, original and unpinned directive text, removed versions,
and block-body checksum. Restoration uses those records to put back
only this run's edits; resetting the content with Git could discard
unrelated local changes.

Confirm the manifest exists and accounts for the removed pins before
[step 3](#3-dut-activation). If unpinning fails:

- Do not rerun it.
    - Content may already have changed before the manifest was saved.
- Do not treat an empty restore as proof that nothing changed.
- Use [Recovery](#recovery).

## 3. DUT activation

**Goal**: Select DUT in both the configuration and the active VM links.

This changes `[default_version]` in `toolchain.ini` *and* re-points the
`/opt/ada/default/<tool>` symlinks the VM's `PATH` goes through for
every unpinned block. Editing the `.ini` alone would leave the DUT run
compiling with the REF toolchain.

```bash
python3 $TC/toolchain_update_set_default.py --toolchain-ini "$INI" \
  --gnat "$DUT_GNAT" --gnatprove "$DUT_GNATPROVE" --gprbuild "$DUT_GPRBUILD"
```

The [default-setting script](toolchain_update_set_default.py) can update
the INI alone when the configured default-link directory is missing.
If it reports that no links were updated, restore the VM's toolchain
layout and rerun the command before testing DUT.

## 4. DUT test run

**Goal**: Record DUT output and distinguish code failures from an
incomplete test run.

```bash
bash $TC/toolchain_update_run.sh dut --run-dir "$RUN_DIR"
```

Inspect `dut.run.yaml` and `dut.make.log`. A nonzero make status can be
expected when DUT breaks code examples, but every error must belong to
an identified code example or an explained baseline failure.

An interrupted driver, failed extraction or skipped course is not a
compiler-regression verdict. Restore the starting state before retrying
a failed run.

## 5. Restoration of the starting setup

**Goal**: Return the content, configuration, and active toolchain to
their starting state before comparison.

Undo [step 2](#2-removal-of-version-pins) and
[step 3](#3-dut-activation) — both were only provisional, to produce a
clean DUT run. This puts the pins back and switches `toolchain.ini` and
the default symlinks back to REF.

```bash
python3 $TC/toolchain_update_restore.py \
  --manifest "$RUN_DIR/unpin_manifest.yaml" \
  --toolchain-ini "$INI" \
  --ref-gnat "$REF_GNAT" --ref-gnatprove "$REF_GNATPROVE" --ref-gprbuild "$REF_GPRBUILD"
```

The [restore script](toolchain_update_restore.py) restores a directive
only if it still matches the manifest's `unpinned_line`. A missing or
changed directive is skipped, and any skipped entry makes the command
exit nonzero. A changed body checksum produces a warning but does not
prevent restoration of a matching directive. That warning means the
comparison may no longer describe the current code; resolve it before
trusting the comparison.

Verify the saved starting bytes and the active toolchain on the VM:

```bash
sha256sum --quiet --check "$RUN_DIR/before.sha256"

python3 $TC/toolchain_update_preflight.py --toolchain-ini "$INI"
```

Also verify restoration on the host before continuing:

- Check `git status` for `content/` and `toolchain.ini`, including added
  or removed files.
    - `$VM_WORK_DIR` contains synced folders, not a Git checkout.
- Confirm that both paths match their starting state.
- Resolve any skipped restore, checksum mismatch, or changed toolchain
  link first.

## 6. Variable-output annotations

**Goal**: Record proposed changes to variable-output annotations for
later application.

The linter flags blocks that may need, or no longer need, the
`ada-run-expect-variable-output` class. Its findings are independent of
this specific update.

The [linter](toolchain_update_lint_variable_output.py) examines source
code, including the preceding blocks of the same project. It looks for
constructs such as printed addresses, random numbers, clock readings,
task identifiers, and output from concurrent tasks. It does not infer
variability from differing numeric output alone. A suggestion to remove
the class means no recognized construct was found; check the code before
accepting it, since the linter's rules do not recognize every possible
source of variable output.

```bash
python3 $TC/toolchain_update_lint_variable_output.py \
  --content-dir content \
  --out "$RUN_DIR/variable_output_candidates.yaml"
```

Review the findings and edit `$RUN_DIR/variable_output_candidates.yaml`
directly. Set each suggestion's `confirmed` value as follows:

| Setting | Decision |
| --- | --- |
| `confirmed: true` | Confirm the proposed change. |
| `confirmed: false` | Reject the suggestion. |
| `confirmed: null` | Leave the suggestion unconfirmed; it will be skipped. |

Pass this file to `apply` in
[step 10](#10-update-application-and-validation), where the `:class:`
edits actually happen. The class records *that* a code example's output
varies. Decide *what* varies afresh during review in
[step 8](#8-ai-analysis-and-human-review); that judgment is not stored
as a reusable rule.

## 7. REF/DUT comparison

**Goal**: Identify output differences and verify the comparison inputs
and coverage.

```bash
python3 $TC/toolchain_update_compare.py \
  --ref-dir "$RUN_DIR/ref" --dut-dir "$RUN_DIR/dut" \
  --report "$RUN_DIR/report.yaml" --examples "$RUN_DIR/examples.yaml" \
  --content-dir content
```

The comparison sends a code example for review when logs differ as text
or a log exists on only one side. Even a difference that looks benign,
such as a pointer address or random number, needs a judgment in
[step 8](#8-ai-analysis-and-human-review). A comparison decision is
meaningful only after checking its inputs and coverage.

A comparison result of `pass` means the recorded logs match. Check the
checker results separately: the code example may have failed in both
runs.

### Comparison records

The [comparison script](toolchain_update_compare.py) reads
`block_info.json` beside each block's logs. It matches REF and DUT using
the normalized absolute source filename and the parser's `line_start`
from that file. In `examples.yaml`, it saves the filename as `rst_file`
and puts the 1-based `.. code::` directive line in `line`. The `key`
combines those two fields and is the value to use for verdicts and fixes.
Several blocks can share a project while having separate checks and pin
decisions.

Each record compares the available `build.log`, `run.log`, and
`prove.log` files:

| Logs for a stage | Entry in `diffs.<stage>` |
| --- | --- |
| Both logs match. | `status: pass`. |
| Both logs exist and differ. | `status: differs`, a `residual_diff` excerpt, and paths to both full logs. |
| A log exists on only one side. | `status: differs`, a `reason`, and only the existing log's path; there is no `residual_diff`. |
| Neither side has a log. | The stage is omitted from `diffs`. |

`failed_stages` lists the stages with differing logs. Any such stage
makes the initial code-example `status` equal to `failed` and creates a
pending review record; it does not establish a compiler regression.
For example, if DUT stops at a build error, REF may have a `run.log`
while DUT has none. Inspect the build output to explain that missing
run stage.

The `residual_diff` is limited to 4,000 characters. Read the full logs
before deciding; the excerpt may omit relevant differences.
[Step 8](#8-ai-analysis-and-human-review) explains the separate checker
outcomes and the review fields.

`report.yaml` summarizes the comparison and identifies the runs it used.

- **Run records.** `meta.ref_run` and `meta.dut_run` contain the
  available REF and DUT run records.
    - The full preflight details remain in the run's `*.toolchain.yaml`
      files.
- **Initial results.** `summary` contains the initial counts and
  decision.
    - The script identifies hidden examples using the courses in
      [`content/hidden.txt`](../../../content/hidden.txt) and the file
      patterns in
      [`content/hidden_contents.txt`](../../../content/hidden_contents.txt).
    - Only published examples count toward the
      [failure threshold](PROCESS.md#threshold). Hidden differences
      still need review.

> **Interrupted or repeated comparison**
>
> - **Before review.** Complete the comparison and check coverage.
>     - The script replaces `examples.yaml` after every 50 comparisons
>       and at the end. A readable file can contain only part of an
>       interrupted comparison.
>     - With no blocks to compare, the script writes a report without
>       updating `examples.yaml`.
> - **Before rerunning comparison.** Preserve the review records and
>   restore the comparison inputs.
>     - A rerun that rebuilds the example records clears saved
>       decisions, fix snapshots, and diffs. Any edits to code remain
>       in the source files.

### Coverage checks

The two runs must cover the intended sources. Check these records
against the courses and files selected by the Makefile:

- Both run records and make logs.
- The checked file/block inventories.
- The comparison totals.

When reconciling coverage:

- Investigate warnings about blocks present on only one side, even when
  the number is small.
- Resolve warnings about unreadable `block_info.json` or unresolved
  directive lines.
    - Unreadable block metadata makes comparison skip the block.
    - An unresolved directive makes it fall back to the parser's start
      line, which may not match the unpin manifest.
- Do not rely on matching counts alone.
    - Both runs can omit the same code examples.
- Reconcile syntax-only and unchecked blocks separately rather than
  equating extraction counts with comparison counts.
    - These blocks may legitimately have no build/run/prove logs.

If identical code blocks share a project:

- Verify that each occurrence was checked with its own preceding project
  sources.
    - The current extractor can reuse an earlier occurrence's sources.
- Do not treat a successful whole-file run or fix check alone as proof
  of coverage in this case.
- Resolve any unverified contexts before accepting the update.

### Checker results

Matching logs can hide checker failures. A syntax or button check can
fail without changing any build, run, or proof log. Check both kinds of
evidence on the VM before deciding whether DUT can be adopted.

#### Comparison data

Confirm that both `$RUN_DIR/ref/` and
`$RUN_DIR/dut/` contain `block_info.json` files and stage logs. Count the
entries in `examples.yaml` with the Python environment from
[Execution requirements](#execution-requirements):

```bash
python3 -c 'import sys, yaml
with open(sys.argv[1], encoding="utf-8") as stream:
    print(len(yaml.safe_load(stream)["examples"]))' "$RUN_DIR/examples.yaml"
```

The count must be positive and match the sum of
`summary.published.total` and `summary.hidden.total` in `report.yaml`.
Resolve missing or inconsistent records before proceeding.

#### Checker failures

Search both output trees, including directories with no stage logs.
The following query lists every checker record whose overall `status_ok`
is `false`. See the [pipeline's checker record format](../../python/rst_code_example_pipeline/src/rst_code_example_pipeline/checks.py).

```bash
python3 -c 'import json, sys
from pathlib import Path
for side in ("ref", "dut"):
    for result in sorted((Path(sys.argv[1]) / side).rglob("block_checks.json")):
        with result.open(encoding="utf-8") as stream:
            if json.load(stream)["status_ok"] is False:
                print(result)' "$RUN_DIR"
```

- **If the query reports a read or parse error**, investigate it before
  using the results.
- **If the failure list is empty**, no failure was found in the saved
  records.
    - Check the inventories for missing checker results before
      treating a run as complete.
- **For each failure listed**, identify the failed checks and compare
  them with the accepted baseline and the review list.
    - Read `block_checks.json` for the failed checks and the sibling
      `block_info.json` for the source file and block line.
    - Stop and report any new checker failure missing from the review
      list.
    - If a REF failure has no corresponding DUT failure, find the
      DUT record for that same block and confirm that its checker
      status is `true`. Note any improvement whose logs match and
      therefore has no review entry. See
      [Code examples that now work](PROCESS.md#code-examples-that-now-work).

## 8. AI analysis and human review

**Goal**: Record AI verdicts and checked fixes, then obtain the user's
decision on every output difference.

### AI verdicts

The AI's verdict records its analysis for the human reviewer. For each
code example that `compare` escalates, `examples.yaml` contains a
`judgment` block with `ai_verdict`, `ai_confidence`, and `ai_reasoning`
left `null`. The comparison script deliberately leaves these fields for
the AI to fill in after inspecting the evidence. It never generates an
`ignored_diff` verdict itself or applies a saved rule for benign output.

This excerpt shows a pending record at an illustrative source location.
The output evidence and other fields are omitted.

```yaml
examples:
  - key: /vagrant/content/example.rst:42
    rst_file: /vagrant/content/example.rst
    line: 42
    project: Example
    status: failed
    disposition: escalated_to_human
    judgment:
      ai_verdict: null
      ai_confidence: null
      ai_reasoning: null
      human_review:
        reviewer: null
        decision: null
        note: null
        timestamp: null
```

The AI fills its three assessment fields through `verdict` or
[records a checked fix](#checking-and-recording). The human review tool
separately fills `human_review` and changes `status` to reflect the final
decision. An AI verdict alone does not resolve the pending human review.

For each code example with `disposition: escalated_to_human` and
`ai_verdict: null`, read the following evidence before recording a
verdict:

| Evidence | What to inspect |
| --- | --- |
| `failed_stages` and `diffs` | Which stages differ, what changed, and whether a log is missing. See [Comparison records](#comparison-records). |
| `classes` | Which failures the block expects. An `ada-expect-compile-error` or `ada-expect-prove-error` block is meant to fail that stage; a new success under DUT is a regression. |
| `ref_check_ok` and `dut_check_ok` | Whether each side satisfied the pipeline's checks, including expected failures. `null` means no readable checker result was found. |
| `ref_toolchain` and `dut_toolchain` | Which tool versions each side actually used. A `selected` entry means a pin. |
| `expect_variable_output` | Whether the author marked the output as variable. |
| Referenced REF/DUT logs under `$RUN_DIR` | The complete output behind the comparison. |

Use the correct line number when identifying a block:

- The key uses the `.. code::` directive's line.
- The make log and the checker's `ERROR at <file>:<line>` name the
  block's last option line instead.
    - For a block with a `:class:` line, this is one below the directive.

### Interpretation of checker results

The actual tool versions and expected failures determine what a change
means. For a pinned block, REF means the version it was pinned to, not
the old default (`ref_toolchain` shows `selected`). A pinned block
decided `ignored_diff` (or `fixed`) is eligible for pin removal at apply
time, subject to the [checks on the current block](#applied-changes).
That is the point of running it unpinned under DUT.

Start from the record's `change_kind`, which says how the checker's own
pass/fail verdict moved between the sides (the checker already accounts
for what a block expects, so an `ada-expect-compile-error` block whose
build newly *succeeds* counts as failing):

| `change_kind` | Checker results | AI response |
| --- | --- | --- |
| `output_differs` | Passes under both REF and DUT. | Judge the output difference. Addresses, random values, and reworded messages may be benign. |
| `regression` | Passes under REF; fails under DUT. | Try a permitted code fix or leave the code example to be pinned. |
| `improvement` | Fails under REF and passes under DUT. | Usually propose `ignored_diff`. Explain the improvement and any pin eligible for removal in `ai_reasoning`. |
| `still_failing` | Fails under both, with different logs. | Compare the failures. Propose `ignored_diff` if the change is acceptable and explain the existing failure in the reasoning. |
| `unknown` | At least one checker result is missing or unreadable. | Investigate the run and its coverage before deciding. If unresolved, leave the human decision pending as `needs_investigation`. |

Read the DUT log even for `output_differs`. An
`ada-expect-compile-error` block is satisfied by *any* build failure,
including a compiler crash ("GNAT BUG DETECTED"). A compiler crash is
`failed`, not a benign difference.

For an `improvement`, the code example may have been broken as
published, or pinned for a failure DUT no longer has. If the prose
describes the old failure, explain that in the reasoning: only a content
author can decide what the code example should show.

### Recording a verdict

Set `example_key` to the value of `key` from the comparison record.
Choose `ignored_diff` for an acceptable difference or `failed` for an
unacceptable one. Give a confidence between `0.0` and `1.0` and
describe what changed and what stayed the same. For example, if only
a printed address changed, use the following command:

```bash
python3 $TC/toolchain_update_fix.py verdict \
  --examples "$RUN_DIR/examples.yaml" --key "$example_key" \
  --verdict ignored_diff --confidence 0.9 \
  --reasoning "Only the printed address changed. Both runs passed their checks."
```

The `verdict` command saves the assessment in `examples.yaml` by
replacing the file. Use the command to write the assessment fields.
For a batch, use `verdict --examples "$RUN_DIR/examples.yaml" --batch FILE`.
`FILE` is a JSON object whose keys are the examples' `key` values and
whose values contain `verdict`, `confidence`, and `reasoning`.

### Code fixes

For every code example whose verdict is `failed`, try to **fix the code
example before leaving it to be pinned**, subject to
[Fixing instead of pinning](PROCESS.md#fixing-instead-of-pinning).

#### Eligibility and block selection

A fix must preserve what the code example shows and keep the surrounding
prose correct. Before editing:

- Decide whether a fix is allowed. It is not allowed when:
    - The code example's point is a diagnostic DUT no longer reports.
    - The prose would have to change to stay true.
    - The change would alter what the code example shows.
- If a fix is not allowed, leave the verdict at `failed` so that the
  code example is pinned to the older toolchain, exactly as published.
  Use `ai_reasoning` to explain what a content author must decide.
  **Never edit prose.**
- Find the block that actually holds the faulty code.
    - The make log's `.rst:line` names the block the checker was
      running. For a project built from several blocks, this is its
      *last* block.
    - The error's file name, such as `<unit>.ads:15:32` in the residual
      diff, identifies the unit's declaring block. Snapshot that block
      using `--block-line` as described under
      [Checking and recording](#checking-and-recording), rather than
      the one the make log names.

#### Checking and recording

Read the DUT log and the block's source. If the cause is a simple code
problem, change only the code block and check it on the VM. Examples
include stricter compiler checks, syntax that changed between compiler
versions, or a missing named association:

```bash
python3 $TC/toolchain_update_fix.py snapshot --examples "$RUN_DIR/examples.yaml" --key "<key>"

#   ... edit the block in content/ ...

python3 $TC/toolchain_update_fix.py check --examples "$RUN_DIR/examples.yaml" --key "<key>" \
  --toolchain-ini "$INI" --dut-gnat "$DUT_GNAT" --dut-gnatprove "$DUT_GNATPROVE" --dut-gprbuild "$DUT_GPRBUILD"
```

The `check` command runs the pipeline's checker with DUT and prints
its logs.

- **Project sources.** The scratch copy includes the block and the
  preceding blocks of the same project. It removes their pins and
  omits later blocks.
    - Keep these preceding blocks in the check. `--code-block-at`
      disables them, which can leave the project without required sources.
    - If the project contains repeated identical blocks, confirm which
      project sources the checker used. See
      [Coverage checks](#coverage-checks) in [step 7](#7-refdut-comparison).
- **Line length.** The command reads and prints the course's
  `MAX_SRC_COLUMNS` limit from its test target. See
  [frontend/Makefile](../../Makefile).
    - If the lookup fails, pass that target's limit with
      `--max-columns N`.
    - If the check reports a line that is too long, wrap it and check
      again. This check can fail even when the code compiles.
- **Toolchain.** The fix is checked with DUT because a successful
  update will use DUT. An aborted update restores the original code.
    - The command clears temporary selected links after checking.
      `toolchain.ini` and the default links stay as they were.
- **Saved results.** The command prints the logs and the path to
  `check.yaml`.
    - `check.yaml` contains the tool versions, checker exit status,
      block checks, and log paths.
    - A missing checker result makes the fix check fail. `record`
      requires a passing saved check.

> **Proof checks across GNATprove versions**
>
> The scratch check puts DUT on `PATH` while the parser still reads the
> restored REF defaults. The checker uses the parsed version to choose
> the switches for GNATprove 12.x or for newer versions.
>
> - When an update crosses that boundary, compare the proof command in
>   the scratch `block_checks.json` with the command from the DUT run.
>     - If the proof switches differ, verify the fix in an isolated
>       environment with DUT defaults active before accepting it.
>     - If you cannot check it with the correct switches, leave the
>       fix pending.

When the faulty code is in an earlier block of the same project:

- Use the file named in the error to identify the block that declares
  it.
- Snapshot *that* block with `--block-line N`, using its directive line
  from the start of the run.
- Run the check on the code example's own key.
    - Keep the earlier block's line count the same. `check` looks for
      the code example's directive at its saved location. `record`
      saves a line shift only after `check` passes.
    - If the edit must move the directive, restore the earlier block
      and leave the fix pending for a separate check.

`snapshot --block-rst FILE` can select a block in a different file.
`check` still copies only the example's file. Keep a cross-file fix out
of this review workflow if the check cannot exercise the edited code.

If the check passes and the block still shows what the prose says it
shows, record the fix. Run `check` again after any further code edit:

```bash
python3 $TC/toolchain_update_fix.py record --examples "$RUN_DIR/examples.yaml" --key "<key>" \
  --description "<what changed and why>" [--note-for-reviewer "<anything the reviewer should weigh>"]
```

The `record` command saves the fix for review.

- **Verdict.** It sets the verdict to `fixed`.
    - The `--confidence` option sets the confidence value. See
      `toolchain_update_fix.py record --help` for its default.
- **Evidence.** It stores the original and fixed text, the diff, and the
  DUT check result under `judgment.fix` in `examples.yaml`.
    - It keeps the earlier first-pass analysis alongside the explanation
      of the fix.

#### Unsuccessful fixes

A fix must pass its check and leave the prose correct.

- If writing the note shows that the prose would have to change, use
  `revert` and pin instead.
- If no simple fix works, put the block back and leave the verdict at
  `failed` so that the code example will be pinned.

#### Before reverting a fix

Check what the revert will replace, especially after a pause or an
interrupted review.

- **Snapshot only.** In `judgment.fix`, `original_lines` contains the
  snapshot and `fixed_lines` is `null`. `revert` replaces the current
  block with the snapshot without checking for intervening edits.
    - Compare the current block with the snapshot and identify which
      changes belong to this fix attempt before running `revert`.
    - If you find unrelated changes or cannot identify the edits,
      preserve the current file and follow [Recovery](#recovery).
- **Recorded fix.** `revert` compares the block with `fixed_lines`.
    - If the current text differs, it reports `not reverted` and
      leaves the block alone.

After these checks, revert the changed code:

```bash
python3 $TC/toolchain_update_fix.py revert --examples "$RUN_DIR/examples.yaml" --key "<key>"
```

Code examples that were already pinned and still differ under DUT may be
fixed too. Removing their pins still requires the
[apply checks](#applied-changes) to succeed.

### Human review

The AI verdict is recorded for the human reviewer, not acted on
automatically.

> **Accepting a checked fix**
>
> Taking a snapshot can make `fixed` available in the review tools
> before the fix has passed `check`. Use `fixed` only when `record` has
> saved the changed text, diff, and successful DUT check. Finish or
> revert any incomplete fix before handing it to the reviewer.

Keep the decision and its explanation in `examples.yaml` through a
review tool. A decision discussed only in chat is unavailable to apply
and to a later reviewer. The tools save each submitted decision
immediately by replacing the YAML file, so review can be interrupted
and resumed. Close a review tool before another tool or verdict command
writes the same file; each tool loads its own copy of the records.

- Every code example still goes to the user regardless of confidence.
    - See [Where you come in](README.md#where-you-come-in) and
      [Judgment calls](PROCESS.md#judgment-calls).
- If a human is running this runbook without an AI session, skip
  straight to the [host GUI](#host-gui) or the
  [review fallbacks](#review-fallbacks).
    - The verdict fields are optional context, not a requirement.

#### Host GUI

The GUI needs a display and a separate Python environment. **Run it on
the host machine, where the display is available.** It needs a host
Python virtual environment with PySide6 and PyYAML installed. The VM's
venv is used for compilation and checking; it is not the
GUI's Python environment.

In a host Bash shell, change to the repository directory and load the
saved run variables:

```bash
source frontend/vm/toolchain_update/.runs/<this-run>/environment.sh
```

This file sets variables such as `RUN_DIR`, identifying the comparison
to review. It does not create or activate a Python virtual environment.
The run's files are available on the host through the synced `frontend/`
directory. Confirm `"$RUN_DIR/examples.yaml"` exists there.

Create the host GUI venv and install its dependencies once:

```bash
python3 -m venv frontend/vm/toolchain_update/.venv

frontend/vm/toolchain_update/.venv/bin/pip install \
  -r frontend/vm/toolchain_update/requirements-gui.txt
```

Then start the GUI using that venv's Python. No activation is needed
when the interpreter is named explicitly:

```bash
frontend/vm/toolchain_update/.venv/bin/python3 \
  frontend/vm/toolchain_update/toolchain_update_review_gui.py \
  --examples "$RUN_DIR/examples.yaml"
```

- **Reading logs.** The GUI shows the full REF and DUT logs for each
  differing stage and highlights the differing lines.
    - Drag the separators to resize the list and log panes.
    - Log paths are absolute paths as seen from the VM. The host tools
      translate `/vagrant/frontend/` and `/vagrant/content/` to this
      checkout and use other paths as written.
    - If a log will not open, check that it is in a synced folder and
      that its recorded VM prefix matches that folder.
- **Saving a decision.** If saving fails, the GUI reports the error
  and keeps the example pending.
    - Resolve the write problem before continuing.
- **Starting the GUI.** If it reports a missing display or PySide6
  installation, check the host setup or use a
  [review fallback](#review-fallbacks).

#### Review fallbacks

The external diff viewer and terminal interface provide alternatives to
the GUI. Use these two fallbacks in the order shown when the GUI is not
wanted.

For these commands, `python3` must be a host Python with PyYAML
installed. The [GUI venv](#host-gui) provides it too; use that venv's
Python when the system Python does not. The terminal tool itself does not
require a display.

```bash
# Launches meld (or --diff-tool tkdiff, vimdiff, ...) per example, asks for
# the decision on the terminal.
python3 frontend/vm/toolchain_update/toolchain_update_review_difftool.py \
  --examples "$RUN_DIR/examples.yaml" --reviewer "<your name>"

# Plain terminal text; requires PyYAML but no GUI toolkit.
python3 frontend/vm/toolchain_update/toolchain_update_review.py \
  --examples "$RUN_DIR/examples.yaml" --reviewer "<your name>"
```

- The [external-viewer tool](toolchain_update_review_difftool.py) opens
  one pair of full logs per differing stage.
    - Close the viewer to reach the terminal decision prompt.
    - If the viewer is unavailable or either log is missing, the tool
      prints the available text.
- The [terminal tool](toolchain_update_review.py) shows the recorded
  `residual_diff` excerpts.
    - When an excerpt is incomplete or absent, open the referenced full
      logs separately.

### Pending decisions

Every output difference needs a final decision before the update can be
applied. Keep going until nothing is left pending; each review tool
reports how many remain.

- A code example marked "needs investigation" stays pending.
    - It comes back the next time a review tool runs, with the note that
      was left.
- [Step 10](#10-update-application-and-validation) refuses to run while
  any code example is pending.
- The review tools skip recorded `ignored_diff`, `fixed`, and `failed`
  decisions.
    - To reopen one, see
      [Changing a saved decision](PROCESS.md#changing-a-saved-decision).

## 9. Update decision

**Goal**: Determine whether the reviewed failure percentage allows the
update to proceed.

Return to the VM shell before this step:

- Set `VM_WORK_DIR` as defined in
  [Execution requirements](#execution-requirements).
- Activate the venv at `$VM_WORK_DIR/venv`.
- Change to `$VM_WORK_DIR`.
- Source the run's `environment.sh` to restore the run variables if
  necessary.

### Report recomputation

The initial comparison in [step 7](#7-refdut-comparison) counted
unresolved differences as failures. The report must reflect the
decisions made in [step 8](#8-ai-analysis-and-human-review). Bring
`report.yaml` up to date with what review actually decided before
trusting its decision:

```bash
python3 $TC/toolchain_update_recompute_report.py \
  --report "$RUN_DIR/report.yaml" --examples "$RUN_DIR/examples.yaml"
```

- **Failure percentage.** The summary counts published and hidden
  examples separately.
    - Only `failed` counts as a failure. `pass`, `ignored_diff`, and
      `fixed` all count toward the total.
    - The script compares the published failure percentage with
      `meta.threshold_percent`.
- **Update decision.** An initial `abort` can become `proceed` after
  review accepts benign differences or checked fixes.
    - Resolve all pending decisions before applying the update, even
      if the failure percentage already permits it. See
      [When the decision is valid](PROCESS.md#when-the-decision-is-valid).

### Abort restoration

Check `$RUN_DIR/report.yaml`'s `summary.decision`. If it says `abort`,
the starting setup must be restored. Do not run
[step 10](#10-update-application-and-validation). `toolchain.ini` should
still match the state restored in
[step 5](#5-restoration-of-the-starting-setup). Revert the fix attempts
from [step 8](#8-ai-analysis-and-human-review).

Before running `revert --all`, inspect every snapshot-only fix as
described in [Before reverting a fix](#before-reverting-a-fix). If any
current block contains changes you cannot safely revert, preserve the
file and use [Recovery](#recovery).

```bash
python3 $TC/toolchain_update_fix.py revert --examples "$RUN_DIR/examples.yaml" --all

sha256sum --quiet --check "$RUN_DIR/before.sha256"

python3 $TC/toolchain_update_preflight.py --toolchain-ini "$INI"
```

Verify restoration before considering the abort complete:

- Read the revert output even when it exits zero.
    - A block changed since its fix was recorded is left untouched and
      reported as `not reverted`.
- Check host `git status` as in
  [step 5](#5-restoration-of-the-starting-setup).
- Verify that the starting content/configuration and REF links are
  restored.
    - Otherwise, use [Recovery](#recovery) and report what remains
      unresolved.

### Conditions for proceeding

A `proceed` decision applies to the reviewed and checked text. If
`summary.decision` says `proceed`, ensure nothing has changed since
review and recomputation, then continue. Any further edit to a checked
fix requires another check and review of the new text.

## 10. Update application and validation

**Goal**: Apply the reviewed decisions and validate the changed content
before pruning or cleanup.

```bash
python3 $TC/toolchain_update_apply.py \
  --report "$RUN_DIR/report.yaml" --examples "$RUN_DIR/examples.yaml" \
  --unpin-manifest "$RUN_DIR/unpin_manifest.yaml" \
  --toolchain-ini "$INI" \
  --dut-gnat "$DUT_GNAT" --dut-gnatprove "$DUT_GNATPROVE" --dut-gprbuild "$DUT_GPRBUILD" \
  --ref-gnat "$REF_GNAT" --ref-gnatprove "$REF_GNATPROVE" --ref-gprbuild "$REF_GPRBUILD" \
  --variable-output-candidates "$RUN_DIR/variable_output_candidates.yaml"
```

### Applied changes

The apply script changes `content/` and `toolchain.ini` according to the
reviewed decisions from [steps 8–9](#8-ai-analysis-and-human-review):

- It applies pins and pin removals.
- It updates the default versions together with the VM's default
  symlinks.
- It applies confirmed `:class:` edits.

For each block, the [apply script](toolchain_update_apply.py) uses its
final status and the unpin manifest as follows:

| Starting pin | Final status | Applied result |
| --- | --- | --- |
| Pinned | `pass`, `ignored_diff`, or `fixed` | Attempts to remove the restored pin, subject to the checks below. |
| Pinned | `failed` | Keeps the restored pin and reports `pin_retained`. |
| Unpinned | `failed` | Adds pins to the versions REF actually used for every tool whose version differed. |
| Unpinned | `fixed` | Keeps the accepted code change and leaves the block unpinned. |
| Unpinned | `pass` or `ignored_diff` | Leaves the block unpinned. |

Apply refuses to run while any code example is pending. Once all
decisions are final, how it applies edits depends on the decision and
the current source.

- **Reverting a rejected fix.** The script attempts to revert the fix
  before applying the decision the reviewer chose instead.
    - If the current block differs from the saved fixed text, the
      revert leaves the block alone and reports a failure. Apply can
      continue with further edits.
- **Removing a pin.** The script compares the restored directive with
  `original_line` and the current block body with the manifest's
  `block_checksum`.
    - A mismatch leaves the pin in place and reports a failed change.
      The checksum check also applies to an accepted fix.
- **Adding a pin.** The script uses the REF version for each tool whose
  version differed between the runs.
    - If the comparison gives no version differences, the script pins
      all three tools to the supplied REF defaults.

The script also adds missing DUT versions to `[toolchains]`. If an edit
fails, follow [Application failures](#application-failures).

A pin also affects the website buttons and automated checks:

| Change | Result | Entry in `report.yaml` |
| --- | --- | --- |
| A block with a button receives a pin. | The button becomes `no_button`, and an equivalent class keeps the check enabled, such as `ada-run` for `run_button`. | `applied.interactivity_lost` |
| A block loses its pin. | Its equivalent classes become buttons again, and those classes are removed. | `applied.interactivity_restored` |

See [What a pin costs](PROCESS.md#what-a-pin-costs) for the button/class
mapping. The script prints the affected blocks, distinguishing published
and hidden ones. Include these changes in the final report in
[step 12](#12-final-report-and-vm-cleanup).

### Application failures

An application error can leave a partially changed setup. If apply
reports an error:

- Stop and keep the report and changed files so that the result can be
  inspected.
    - Some files may already have changed, and DUT may already be the
      VM's default toolchain.
    - The script does not undo completed changes when a later change
      fails.
- Read the diagnostics and inspect the changed files and links. If the
  script saved `applied.changes`, look for `ok: false` entries.
    - A failure while updating the defaults can occur before the script
      saves the `applied` section.
- Do not run [step 11](#11-toolchain-configuration-pruning) or
  [step 12](#12-final-report-and-vm-cleanup) until the failure is
  understood.
- Follow [Recovery](#recovery) to restore the starting state before
  trying again.
    - Running apply twice on the same content can add the same version
      pins twice.

### Validation of applied content

Validation must be complete before pruning or cleanup. Before pruning:

- Inspect the complete host diff for `content/` and `toolchain.ini`
  against the recorded starting state.
    - A git diff may also include edits that predate this run.
- Compare accepted fixes with the text actually left in the files.
    - An earlier passing check does not cover later edits.

#### Host file inventory

The VM needs the complete list of files changed by this run. On the
host, from the repository root with the run variables loaded as in
[step 8](#8-ai-analysis-and-human-review), save the changed ReST file
list:

```bash
git diff --name-only HEAD -- content | sed -n '/\.rst$/p' > "$RUN_DIR/changed-rst.txt"
```

Reconcile this list with the saved starting files and the fix/apply
records:

- Include every file changed by this run.
- Distinguish those changes from any pre-existing edits.

#### VM checks

Validation must include later blocks of shared projects as well as the
blocks directly edited. On the VM, from `$VM_WORK_DIR` in the activated
venv, check every file on that list in full:

- For each course, read `MAX_SRC_COLUMNS` from its test target in
  [frontend/Makefile](../../Makefile) and use that value for
  `<course-limit>` below.
- Check courses with different limits separately.
- Use a fresh output directory for each file or group.

Run the whole-file checks and preflight:

```bash
python3 frontend/tests/compile_blocks.py --keep_files \
  --max-columns <course-limit> \
  --build-dir "$RUN_DIR/validation/<distinct-file-or-group>" \
  <whole-changed-rst-file-or-files>

python3 $TC/toolchain_update_preflight.py --toolchain-ini "$INI"
```

Inspect both command status and the resulting checker records:

- Every new failure blocks pruning and cleanup.
- Any accepted baseline failure must match the record made after REF.
- Confirm that fixed code examples use DUT and pinned code examples use
  their recorded versions.
- For repeated identical blocks, also verify the project sources as
  described in [step 7](#7-refdut-comparison).
    - A fresh output directory does not prevent reuse between
      occurrences within the same file.

#### Rendered documentation

Changes to directive headers or options also need a formatting check. If
they changed, build the affected units with Sphinx using the normal
frontend environment:

```bash
make -C frontend local UNIT=courses/<affected-course>
```

Record the checks and outcomes in the run's final report. The decision
`proceed` authorizes the reviewed update; it is not proof that the final
content was applied and validated successfully. Only continue when that
validation is complete.

## 11. Toolchain configuration pruning

**Goal**: Keep only default versions and versions still required by
explicit content pins.

Do not carry unused older versions forward merely because they were
listed before this update.

```bash
python3 $TC/toolchain_update_prune_ini.py --toolchain-ini "$INI" --content-dir content
```

Inspect the resulting `toolchain.ini`:

- **Check that required versions are listed.** Every current default and
  every remaining content pin must appear under `[toolchains]` for its
  tool.
    - Add any missing required version before the removal preview. The
      [pruning script](toolchain_update_prune_ini.py) filters the existing
      lists, so it cannot add a missing version.
- **Check that listed versions are required.** Every retained non-default
  version must correspond to a content pin whose need was checked during
  review.
    - If no pins remain, each tool's list should contain only its default
      version.

This step changes the configuration;
[step 12](#12-final-report-and-vm-cleanup) removes the unused
installations.

## 12. Final report and VM cleanup

**Goal**: Present the final results and obtain the user's approval
before deleting unused toolchain versions from the epub VM.

### Removal preview

The final report must identify exactly which installed versions would be
removed. Run the cleanup without deletion first:

```bash
bash $TC/toolchain_update_vm_cleanup.sh
```

The [cleanup script](toolchain_update_vm_cleanup.sh) uses the pruned
`[toolchains]` lists to determine which versions to keep. It checks the
complete removal list against both default and selected links before
deleting any version.

- **If a link points to a proposed removal**, cleanup stops before
  removing anything. Resolve the reported conflict before retrying.
    - For an incorrect default link, use the
      [default-setting command](#3-dut-activation) with the intended
      versions.
    - For an unexpected selected link, follow the preflight guidance in
      [step 1](#1-ref-test-run).
    - After resolving the conflict, run preflight and the preview again.
- **If the preview completes**, use its list in the final report. The
  proposed removals concern VM installations. The shared download
  cache stays available.

### Final report and approval

The user needs the final results and the proposed removals before
deciding whether to approve cleanup. Present a report covering:

| Topic | Required information |
| --- | --- |
| Update outcome | The policy decision from `$RUN_DIR/report.yaml`'s `summary.decision` and the separate result of [final validation](#validation-of-applied-content) in [step 10](#10-update-application-and-validation). |
| Check results | Pass/fail counts for published and hidden code examples, reported separately. |
| Code changes and pins | Which code examples were fixed, received a new pin, lost a pin, or kept one. `pin_retained` means a pinned code example still fails under DUT. |
| Website buttons | Which code examples lost or regained buttons: `interactivity_lost` and `interactivity_restored` in the report's `applied` section, distinguishing published and hidden code examples. |
| Proposed removals | The exact toolchain versions that the cleanup dry run would remove from the epub VM. |

Explain two details when presenting the report:

- Every line number in `applied` was recorded *before* this run's edits.
    - An inserted `:class:` line or a fix moves later blocks.
    - `$RUN_DIR/line_shifts.yaml` records every shift.
- A new pin names every tool whose version differed between the runs.
  This includes GPRbuild if its version differed, or if the script fell
  back to pinning all three REF defaults. See
  [What a pin costs](PROCESS.md#what-a-pin-costs).

**Stop and present this report to the user before deleting anything.**
Ask explicitly whether cleanup may run, and wait for approval. This
approval is required because cleanup deletes installed toolchain
versions.

### Approved removal

Run the deletion command only after the user explicitly approves the
cleanup. In a resumed shell, source the saved `environment.sh` as in
[Run records and saved environment](#run-records-and-saved-environment).

- Confirm that `LEARN_VM_TOOLCHAIN_ROOT` matches the current
  `toolchain.ini` root. The cleanup preview reads the INI and the
  [removal helper](../vm_cache_gnat_remove.sh) uses the exported value.
- Run the [removal preview](#removal-preview) again immediately before
  deletion. Cleanup calculates the list each time it runs.
    - If there is nothing to remove, stop here.
    - If the list differs from the approved list, present the revised
      list and wait for approval before deleting anything.
    - Keep the configuration and installations stable between the
      final preview and deletion.

```bash
bash $TC/toolchain_update_vm_cleanup.sh --delete
```

## Recovery

**Goal**: Restore only this run's changes while preserving its evidence
and any unrelated edits.

Before starting recovery:

- Keep the run directory and its evidence.
- Stop all commands that read the synced content before changing it on
  the host.
- Restore the run's environment in a VM login shell:
    - Set `VM_WORK_DIR` as defined in
      [Execution requirements](#execution-requirements).
    - Activate the venv at `$VM_WORK_DIR/venv`.
    - Change to `$VM_WORK_DIR`.
    - Source this run's saved `environment.sh` to recover its REF/DUT
      versions.

### Recovery by failure stage

The recovery path depends on which changes the interrupted run made:

- **Interrupted [steps 2–4](#2-removal-of-version-pins):**
    - When the manifest is complete, use
      [step 5](#5-restoration-of-the-starting-setup) to restore the pins
      and REF defaults.
    - Verify the saved checksums, host status, and preflight afterward.
    - Do not continue with comparison until restoration and the run's
      coverage have been checked.
- **Missing/incomplete manifest or skipped restore:**
    - The content may already be edited even when restore reports zero
      restored and zero skipped.
    - Extract `before.tar.gz` into a separate recovery directory under
      the run directory as described in
      [Inspection of saved files](#inspection-of-saved-files).
    - Compare the affected files with it, and restore only the run's
      changes after checking for unrelated edits.
- **Abort with unreverted fixes, or failed apply:**
    - Compare the current files, report, and edit ledger against the
      saved starting state.
        - An apply failure can leave a mixture of completed and failed
          edits plus DUT as the default.
    - Preserve that result for inspection before restoring affected
      files.
    - Do not simply run apply again.

### Inspection of saved files

Extract copies of the saved files for comparison without overwriting
current content:

```bash
RECOVERY_DIR=$(mktemp -d "$RUN_DIR/recovery.XXXXXX")

tar -xzf "$RUN_DIR/before.tar.gz" -C "$RECOVERY_DIR"
```

### REF restoration and verification

The saved content and configuration must agree with the active tools.
After restoring content and configuration for a rollback, re-point the
live links explicitly to the saved REF versions and verify both halves:

```bash
python3 $TC/toolchain_update_set_default.py --toolchain-ini "$INI" \
  --gnat "$REF_GNAT" --gnatprove "$REF_GNATPROVE" --gprbuild "$REF_GPRBUILD"

sha256sum --quiet --check "$RUN_DIR/before.sha256"

python3 $TC/toolchain_update_preflight.py --toolchain-ini "$INI"
```

Complete rollback as follows:

- Verify host status for added or removed files.
- Restore only the changes made by this run and preserve unrelated
  edits.
- If safe restoration is unclear, stop and report the affected paths and
  remaining state to the user.

Toolchain removal is a separate step after a successful update.
