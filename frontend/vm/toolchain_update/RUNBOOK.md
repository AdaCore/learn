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

Run the toolchain commands on the **epub VM**. It has `gnat`,
`gnatprove`, and `gprbuild`; the web VM only has `gnat`. Host-side
review and Git commands are identified below.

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
```

### Version selection

The version check proposes DUT versions for the user to confirm. List
what is available:

```bash
python3 $TC/toolchain_update_check_versions.py --toolchain-ini "$INI"
```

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
  DUT_GNAT DUT_GNATPROVE DUT_GPRBUILD RUN_DIR > "$RUN_DIR/environment.sh"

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
- The Vagrantfile syncs only `./frontend` and `./content` into the VM
  and disables syncing the repository root itself.
- Output outside those paths stays on the VM's disk and is invisible
  from the host. The review GUI in
  [step 8](#8-ai-analysis-and-human-review) runs on the host.

### DUT installation

The confirmed tool versions must be installed before
[step 3](#3-dut-activation):

```bash
bash $TC/../vm_cache_gnat_install.sh gnat "$DUT_GNAT"

bash $TC/../vm_cache_gnat_install.sh gnatprove "$DUT_GNATPROVE"

bash $TC/../vm_cache_gnat_install.sh gprbuild "$DUT_GPRBUILD"
```

## 1. REF test run

**Goal**: Record the behavior of the published code examples with their
existing pins.

The REF run respects existing pins, matching what is published. The run
script:

- Checks that the compiler on `PATH` is the one `toolchain.ini` names
  and stops if it is not.
- Runs `make cleanall`, which deletes all of `frontend/dist/`, including
  any local website build.
- Runs `make -k` so that one failing course does not hide the others.
- Records make's exit status in `$RUN_DIR/ref.run.yaml` rather than
  stopping on it, and moves `dist/test_output` into `$RUN_DIR/ref/`.

```bash
bash $TC/toolchain_update_run.sh ref --run-dir "$RUN_DIR"
```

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

Every code example whose output is not bit-identical is escalated for
review. Even a difference that looks benign, such as a pointer address
or random number, needs a judgment in
[step 8](#8-ai-analysis-and-human-review). A comparison decision is
meaningful only after checking its inputs and coverage.

A comparison result of `pass` means the recorded logs match. Check the
checker results separately: the code example may have failed in both
runs.

### Coverage checks

The two runs must cover the intended sources. Check these records
against the courses and files selected by the Makefile:

- Both run records and make logs.
- The checked file/block inventories.
- The comparison totals.

When reconciling coverage:

- Investigate warnings about blocks present on only one side, even when
  the number is small.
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

Matching logs can hide checker failures. Before deciding whether DUT can
be adopted, check that both runs produced comparison data and inspect
every failure reported by the pipeline's checker. The comparison reads
build/run/prove logs, which can remain identical even when a syntax or
button check fails. Run this check on the VM:

```bash
python3 $TC/toolchain_update_check_results.py --run-dir "$RUN_DIR"
```

Interpret the check's result as follows:

- The script stops with an error if comparison data is missing or empty,
  or the report total differs from the number of comparison code
  examples.
- Otherwise, it prints the counts and every recorded checker failure.
    - A listed failure still needs a decision.
    - A zero exit status does not mean every code example passed.
- Compare the failures with the code examples sent for review.
    - If a new checker failure is missing from that list, stop and
      report it before accepting the update.
- Verify that the runs covered all intended source files.
    - Matching counts alone cannot prove that.

## 8. AI analysis and human review

**Goal**: Record AI verdicts and checked fixes, then obtain the user's
decision on every output difference.

### AI verdicts

The AI's verdict records its analysis for the human reviewer. For each
code example that `compare` escalates, `examples.yaml` contains a
`judgment` block with `ai_verdict`, `ai_confidence`, and `ai_reasoning`
left `null`. The comparison script deliberately leaves these fields for
the AI to fill in; see its [docstring](toolchain_update_compare.py).

For each code example with `disposition: escalated_to_human` and
`ai_verdict: null`, read the following evidence before recording a
verdict:

| Evidence | What to inspect |
| --- | --- |
| `failed_stages` and each stage's `residual_diff` | Which stages differ and what changed. |
| `classes` | Which failures the block expects. An `ada-expect-compile-error` or `ada-expect-prove-error` block is meant to fail that stage; a new success under DUT is a regression. |
| `ref_toolchain` and `dut_toolchain` | Which tool versions each side actually used. A `selected` entry means a pin. |
| `expect_variable_output` | Whether the author marked the output as variable. |
| Referenced REF/DUT logs under `$RUN_DIR` | The complete output behind the comparison. |

Use the following command to record the verdict. It writes
`examples.yaml` atomically, as the other scripts do; do not edit the
verdict fields by hand:

```bash
python3 $TC/toolchain_update_fix.py verdict --examples "$RUN_DIR/examples.yaml" --key "<key>" \
  --verdict ignored_diff|failed --confidence <0.0-1.0> \
  --reasoning "<short, concrete: what was compared, what matched, what didn't>"
```

With more than a handful of code examples, write the verdicts to a JSON
file
(`{"<key>": {"verdict": ..., "confidence": ..., "reasoning": ...}, ...}`)
and record them in one go with `verdict --examples ... --batch <file>`;
it spares quoting every reasoning text on a command line.

Use the correct line number when identifying a block:

- The key uses the `.. code::` directive's line.
- The make log and the checker's `ERROR at <file>:<line>` name the
  block's last option line instead.
    - For a block with a `:class:` line, this is one below the directive.

### Interpretation of checker results

The actual tool versions and expected failures determine what a change
means. For a pinned block, REF means the version it was pinned to, not
the old default (`ref_toolchain` shows `selected`). A pinned block
decided `ignored_diff` (or `fixed`) loses its pin at apply time — that
is the point of running it unpinned under DUT.

Start from the record's `change_kind`, which says how the checker's own
pass/fail verdict moved between the sides (the checker already accounts
for what a block expects, so an `ada-expect-compile-error` block whose
build newly *succeeds* counts as failing):

| `change_kind` | Checker results | AI response |
| --- | --- | --- |
| `output_differs` | Passes under both REF and DUT. | Judge the output difference. Addresses, random values, and reworded messages may be benign. |
| `regression` | Passes under REF; fails under DUT. | Try a permitted code fix or leave the code example to be pinned. |
| `improvement` | Fails under REF; passes under DUT. | Usually propose `ignored_diff`: the code example now works, and any old pin is dropped when the update is applied. Explain this in `ai_reasoning`. |
| `still_failing` | Fails under both; only the failure output differs. | Usually propose `ignored_diff` because nothing changes for the reader. Mention the existing failure in the reasoning so that it gets noticed. |

Read the DUT log even for `output_differs`. An
`ada-expect-compile-error` block is satisfied by *any* build failure,
including a compiler crash ("GNAT BUG DETECTED"). A compiler crash is
`failed`, not a benign difference.

For an `improvement`, the code example may have been broken as
published, or pinned for a failure DUT no longer has. If the prose
describes the old failure, explain that in the reasoning: only a content
author can decide what the code example should show.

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

The `check` command runs the pipeline's own checker with DUT and prints
its logs:

- It uses a scratch copy of the file containing the block and the
  earlier blocks of the same project that it depends on.
- It reads the course's `MAX_SRC_COLUMNS` value from the corresponding
  test target in [frontend/Makefile](../../Makefile) and prints the limit
  it uses.
- A fix that compiles can still fail on a line that is too long. Wrap
  the line and check again.
- It leaves `toolchain.ini` and the VM's links unchanged.

The repeated-block limitation in [step 7](#7-refdut-comparison) also
applies to this scratch check. Confirm the intended project sources
before accepting its result.

When the faulty code is in an earlier block of the same project:

- Use the file named in the error to identify the block that declares
  it.
- Snapshot *that* block with
  `--block-line <its directive line, as in the committed file>`.
- Run the check on the code example's own key.

If the check passes and the block still shows what the prose says it
shows, record the fix:

```bash
python3 $TC/toolchain_update_fix.py record --examples "$RUN_DIR/examples.yaml" --key "<key>" \
  --description "<what changed and why>" [--note-for-reviewer "<anything the reviewer should weigh>"]
```

The `record` command saves the fix for review:

- It sets the verdict to `fixed`.
    - The `--confidence` option sets the confidence value; see
      `toolchain_update_fix.py record --help` for its default.
- It keeps the diff for the reviewer.
- It appends the earlier first-pass analysis to the reasoning rather than
  replacing it.

#### Unsuccessful fixes

A fix must pass its check and leave the prose correct.

- If writing the note shows that the prose would have to change, use
  `revert` and pin instead.
- If no simple fix works, put the block back and leave the verdict at
  `failed` so that the code example will be pinned.

Revert the changed code with:

```bash
python3 $TC/toolchain_update_fix.py revert --examples "$RUN_DIR/examples.yaml" --key "<key>"
```

Code examples that were already pinned and still differ under DUT may be
fixed too; a fixed one loses its pin at apply time.

### Human review

The AI verdict is recorded for the human reviewer, not acted on
automatically.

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

### Abort restoration

Check `$RUN_DIR/report.yaml`'s `summary.decision`. If it says `abort`,
the starting setup must be restored. Do not run
[step 10](#10-update-application-and-validation). `toolchain.ini` should
still match the state restored in
[step 5](#5-restoration-of-the-starting-setup); revert the fix attempts
from [step 8](#8-ai-analysis-and-human-review):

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

It refuses to run while any code example is pending.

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
- Find the failed changes in `applied.changes`, using the entries with
  `ok: false`.
    - The script exits nonzero if any change cannot be applied.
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

- Every retained non-default version must correspond to a remaining
  content pin whose need was checked during review.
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
- A new pin names every tool whose version differed between the runs;
  see [What a pin costs](PROCESS.md#what-a-pin-costs).
    - A build or prove regression therefore also pins GPRbuild, keeping
      that version installed.

**Stop and present this report to the user before deleting anything.**
Ask explicitly whether cleanup may run, and wait for approval. This
approval is required because cleanup deletes installed toolchain
versions.

### Approved removal

Run the deletion command only after the user explicitly approves the
cleanup:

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
