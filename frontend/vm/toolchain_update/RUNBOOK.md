# Toolchain update runbook

This runbook gives an AI session the exact, ordered steps for one GNAT
toolchain update comparison. Follow the commands and decision rules
literally, filling in the confirmed DUT versions. A human can also
follow the same procedure. The reasoning behind each step is in
[README.md](README.md) and [PROCESS.md](PROCESS.md).

REF is the current toolchain setup, including any pins. DUT is the set
of toolchain versions selected for testing.

The goal is to adopt DUT and remove obsolete toolchain requirements.
Changing the defaults alone does not complete the update. Fix code
examples where practical while preserving what they teach, remove
unnecessary version pins, and retain an older version only when a code
example still needs it. [Steps 11–12](#11-toolchain-configuration-pruning) remove unused versions from the
configuration and, after approval, from the VM.

Run the toolchain commands on the **epub VM**. It has `gnat`,
`gnatprove`, and `gprbuild`; the web VM only has `gnat`. Host-side
review and Git commands are identified below. In the VM shell, activate
the venv and use `/vagrant` as the working directory:

```bash
source /vagrant/venv/bin/activate
cd /vagrant
```

All paths below are relative to the repository root unless stated
otherwise. `TC=frontend/vm/toolchain_update` is used as shorthand. Run
shell scripts with `bash <script>` so they do not depend on executable
permissions.

Record the source revision and starting state of `content/` and
`toolchain.ini`, including any existing local edits. The snapshots in
[step 0](#0-run-setup) preserve that state for comparison and recovery. Keep the source
files and toolchain selection unchanged by other operations while the
comparison and checks are running.

Stop on a failed command unless the step explicitly describes that
failure as data. In particular, the run script's exit status and the
recorded make exit status have different meanings. If a command fails or
the session is interrupted during or after [step 2](#2-removal-of-version-pins), follow [Recovery](#recovery)
below before restarting; the steps are not safe to repeat
indiscriminately.

## 0. Run setup

**Goal**: Agree on DUT versions and save the starting state needed for
comparison and recovery.

```bash
TC=frontend/vm/toolchain_update
INI=frontend/python/rst_code_example_pipeline/src/rst_code_example_pipeline/data/toolchain.ini
export LEARN_VM_CACHE_GNAT=/vagrant_cache/gnat   # the shared download cache, as in the Vagrantfile
```

List what's available and get a proposed DUT version for each tool:

```bash
python3 $TC/toolchain_update_check_versions.py --toolchain-ini "$INI"
```

Confirm the proposal (normally the latest stable release of each tool)
with whoever asked for the update, or substitute a specific version they
named, then record both REF (whatever `toolchain.ini` already says) and
DUT (the confirmed versions):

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

declare -p TC INI REF_GNAT REF_GNATPROVE REF_GPRBUILD \
  DUT_GNAT DUT_GNATPROVE DUT_GPRBUILD RUN_DIR > "$RUN_DIR/environment.sh"
tar -czf "$RUN_DIR/before.tar.gz" content "$INI"
find content -type f -name '*.rst' -print0 | sort -z | \
  xargs -0 sha256sum > "$RUN_DIR/before.sha256"
sha256sum "$INI" >> "$RUN_DIR/before.sha256"
```

Keep the printed or recorded `RUN_DIR` path with the session notes. Each
run needs a fresh directory: reusing one can mix old code examples,
decisions, manifests and line shifts with a new comparison. The archive
preserves the starting content and configuration, including recovery
information that could be missing from a partially written unpin
manifest.

In a new VM shell, activate the same venv, return to `/vagrant`, and
source that run's `environment.sh`; also repeat the cache export from
above. Do not re-read the REF versions from a provisionally changed
`.ini`.

`RUN_DIR` lives inside this tool's own folder
(`frontend/vm/toolchain_update/.runs/`, ignored by git through the
folder's `.gitignore`), which is under `frontend/` — the Vagrantfile
only syncs `./frontend` and `./content` into the VM
(`config.vm.synced_folder '.', '/vagrant', disabled: true` disables
syncing the root itself). A run's output has to be inside one of the
synced paths, or it's stuck on the VM's own disk and invisible from the
host — which matters because the review GUI ([step 8](#8-ai-analysis-and-human-review)) runs on the host,
not the VM.

Make sure the DUT versions are installed before [step 3](#3-dut-activation):

```bash
bash $TC/../vm_cache_gnat_install.sh gnat "$DUT_GNAT"
bash $TC/../vm_cache_gnat_install.sh gnatprove "$DUT_GNATPROVE"
bash $TC/../vm_cache_gnat_install.sh gprbuild "$DUT_GPRBUILD"
```

## 1. REF test run

**Goal**: Record the behavior of the published code examples with their
existing pins.

Respects whatever pins exist today — this is what's actually published.
The script first checks that the compiler on `PATH` is the one
`toolchain.ini` names and stops if not; then it runs `make -k` (so one
failing course doesn't hide the others), records make's exit status in
`$RUN_DIR/ref.run.yaml` rather than stopping on it, and moves
`dist/test_output` into `$RUN_DIR/ref/`. Note that the `make cleanall`
it runs first deletes all of `frontend/dist/`, including any local
website build.

```bash
bash $TC/toolchain_update_run.sh ref --run-dir "$RUN_DIR"
```

Inspect `ref.run.yaml` and `ref.make.log` before unpinning. A zero exit
from the wrapper does not mean make passed. Every reference failure must
be explained and recorded before continuing; an infrastructure failure
or an unexplained missing course invalidates the baseline. If an
existing content failure is accepted as part of the baseline, record its
exact file, block and failed checks so it can be distinguished from a
new failure.

## 2. Removal of version pins

**Goal**: Let the DUT run use the selected versions for every code example
while preserving pins for restoration.

```bash
python3 $TC/toolchain_update_unpin.py \
  --content-dir content \
  --manifest "$RUN_DIR/unpin_manifest.yaml"
```

Confirm the manifest exists and accounts for the removed pins before
[step 3](#3-dut-activation). If unpinning fails, content may already have changed before its
manifest was saved. Do not rerun it or treat an empty restore as proof
that nothing changed; use [Recovery](#recovery).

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
an identified code example or an explained baseline failure. An
interrupted driver, failed extraction or skipped course is not a
compiler-regression verdict. Restore the starting state before retrying
a failed run.

## 5. Restoration of the starting setup

**Goal**: Return the content, configuration, and active toolchain to
their starting state before comparison.

Undo [step 2](#2-removal-of-version-pins) and [step 3](#3-dut-activation) — both were only provisional, to produce a clean DUT
run. This puts the pins back and switches `toolchain.ini` and the
default symlinks back to REF.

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

Also check `git status` for `content/` and `toolchain.ini` on the host,
including added or removed files. Both paths must match their starting
state before continuing. `/vagrant` on the VM is a pair of synced
folders, not a git checkout. A skipped restore, checksum mismatch or
changed toolchain link must be resolved first.

## 6. Variable-output annotations

**Goal**: Record proposed changes to variable-output annotations for
later application.

Independent of this specific update, but worth running alongside it —
flags blocks that may need (or no longer need) the
`ada-run-expect-variable-output` class.

```bash
python3 $TC/toolchain_update_lint_variable_output.py \
  --content-dir content \
  --out "$RUN_DIR/variable_output_candidates.yaml"
```

Review the findings and edit `$RUN_DIR/variable_output_candidates.yaml`
directly: for each block that needs a change, set `confirmed: true` (or
`false` to reject it). Leave `confirmed: null` on anything not worth
acting on; it will be skipped. This file is passed to `apply` in [step 10](#10-update-application-and-validation), which is where the `:class:` edits themselves actually happen — the
class only records *that* a code example's output varies; *what* varies
in a given comparison is decided fresh at review time ([step 8](#8-ai-analysis-and-human-review)), not
stored anywhere.

## 7. REF/DUT comparison

**Goal**: Identify output differences and verify the comparison inputs
and coverage.

```bash
python3 $TC/toolchain_update_compare.py \
  --ref-dir "$RUN_DIR/ref" --dut-dir "$RUN_DIR/dut" \
  --report "$RUN_DIR/report.yaml" --examples "$RUN_DIR/examples.yaml" \
  --content-dir content
```

Every code example whose output isn't bit-exact is escalated here —
there's no automatic pass for an obviously-benign difference (a pointer
address, a random number) at this step; that judgment happens in [step 8](#8-ai-analysis-and-human-review).
A comparison decision is meaningful only after checking its inputs and
coverage.

A comparison result of `pass` means the recorded logs match. Check the
checker results separately: the code example may have failed in both
runs.

Check both run records and make logs, the checked file/block
inventories, and the comparison totals against the courses and files
selected by the Makefile. A warning about blocks present on one side
requires investigation even when the number is small. Matching counts
alone are insufficient: both runs can omit the same code examples.
Syntax-only and unchecked blocks may legitimately have no
build/run/prove logs, so reconcile those separately rather than equating
extraction counts with comparison counts.

If identical code blocks share a project, verify that each occurrence
was checked with its own preceding project sources. The current
extractor can reuse an earlier occurrence's sources. A successful
whole-file run or fix check alone does not establish coverage in this
case. Resolve any unverified contexts before accepting the update.

Before deciding whether DUT can be adopted, check that both runs
produced comparison data and inspect every failure reported by the
pipeline's checker. The comparison reads build/run/prove logs, which can
remain identical even when a syntax or button check fails. Run this
check on the VM:

```bash
python3 $TC/toolchain_update_check_results.py --run-dir "$RUN_DIR"
```

The script stops with an error if comparison data is missing or empty,
or the report total differs from the number of comparison code examples.
Otherwise it prints the counts and every recorded checker failure. A
listed failure still needs a decision; a zero exit status does not mean
every code example passed. Compare the failures with the code examples
sent for review. If a new checker failure is missing from that list,
stop and report it before accepting the update. Also verify that the
runs covered all intended source files; matching counts alone cannot
prove that.

## 8. AI analysis and human review

**Goal**: Record AI verdicts and checked fixes, then obtain the user's
decision on every output difference.

Every code example `compare` couldn't resolve gets a `judgment` block in
`examples.yaml` with `ai_verdict`/`ai_confidence`/`ai_reasoning` left
`null` — `compare` deliberately doesn't fill these in itself (see its
own docstring). If an AI session is running this RUNBOOK, this is where
it fills them in: for each code example with
`disposition: escalated_to_human` and `ai_verdict: null`, read its
`failed_stages` and each differing stage's `residual_diff`, its
`classes` (an `ada-expect-compile-error` or `ada-expect-prove-error`
block is *meant* to fail that stage, so a DUT that newly succeeds there
is the regression), its `ref_toolchain`/ `dut_toolchain` (which versions
each side actually ran under; a `selected` entry means a pin), its
`expect_variable_output` flag, and the referenced ref/dut logs under
`$RUN_DIR`, then record the verdict (this writes `examples.yaml` the
same atomic way every other script does; don't edit the file by hand):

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

A note on line numbers: the key is the `.. code::` directive's line; the
make log and the checker's `ERROR at <file>:<line>` name the block's
last option line instead, which is one below the directive for a block
with a `:class:` line.

For a pinned block, "REF" means the version it was pinned to, not the
old default (`ref_toolchain` shows `selected`). A pinned block decided
`ignored_diff` (or `fixed`) loses its pin at apply time — that is the
point of running it unpinned under DUT.

Start from the record's `change_kind`, which says how the checker's own
pass/fail verdict moved between the sides (the checker already accounts
for what a block expects, so an `ada-expect-compile-error` block whose
build newly *succeeds* counts as failing):

- `output_differs`: the checker is satisfied on both sides; judge the
  output (addresses, random values, reworded messages are benign). Read
  the DUT log even so: an `ada-expect-compile-error` block is satisfied
  by *any* build failure, including a compiler crash ("GNAT BUG
  DETECTED"), which is a `failed`, not a benign difference.
- `regression`: passed under REF, fails under DUT; fix the code example
  or let it be pinned (next paragraphs).
- `improvement`: failed under REF, passes under DUT. The code example
  was broken as published, or pinned for a failure DUT no longer has,
  and works now. The verdict is normally `ignored_diff` — the code
  example passes from now on, and a pin it had is dropped at apply time — with `ai_reasoning` saying so. The exception is prose that
  describes the old failure: then say that in the reasoning, since only
  a content author can decide what the code example should show.
- `still_failing`: fails on both sides, only the failure's output
  differs; usually `ignored_diff` (nothing changes for the reader), and
  worth a sentence in the reasoning so the broken code example gets
  noticed.

Then, for every code example whose verdict is `failed`, try to **fix the
code example before leaving it to be pinned** (PROCESS.md's "Fixing
instead of pinning"): read the DUT log and the block's source, and if
the cause is a simple one in the code example's code (DUT is stricter
about something the code example gets slightly wrong, a construct whose
syntax changed between compiler versions, a missing named association),
change the code block — only the block, not the prose around it — and
check it, on the VM:

```bash
python3 $TC/toolchain_update_fix.py snapshot --examples "$RUN_DIR/examples.yaml" --key "<key>"
#   ... edit the block in content/ ...
python3 $TC/toolchain_update_fix.py check --examples "$RUN_DIR/examples.yaml" --key "<key>" \
  --toolchain-ini "$INI" --dut-gnat "$DUT_GNAT" --dut-gnatprove "$DUT_GNATPROVE" --dut-gprbuild "$DUT_GPRBUILD"
```

Find the block that actually holds the faulty code first: the make log's
`.rst:line` names the block the checker was running, which for a project
built from several blocks is its *last* block, while the error's file
name (`<unit>.ads:15:32` in the residual diff) says which block declares
that unit. Snapshot that block (`--block-line`, below), not the one the
log names.

Before any of that, decide whether a fix is allowed at all: it is not
when the code example's point is a diagnostic DUT no longer reports,
when the prose would have to change to stay true, or when the change
would alter what the code example shows (PROCESS.md's "Fixing instead of
pinning" lists the cases). Then the verdict stays `failed` — the code
example is pinned to the older toolchain, exactly as published — and
`ai_reasoning` says what a content author would have to decide. Never
edit prose.

`check` runs the pipeline's own checker on the code example's block with
DUT — on a scratch copy of the file holding that block and the earlier
blocks of the same project it is built from — and prints its logs. It
applies the course's line-width limit from the Makefile (50 columns for
Intro to Ada and Advanced Ada, 80 for the others) and prints which, so a
fix that compiles can still fail on a line that is too long; wrap it and
check again. It leaves `toolchain.ini` and the VM's links alone.

The repeated-block limitation in [step 7](#7-refdut-comparison) also applies to
this scratch check. Confirm the intended project sources before
accepting its result.

When the faulty code is in an earlier block of the same project (the
error names a file that block declares), snapshot *that* block instead
with `--block-line <its directive line, as in the committed file>`; the
check is still run on the code example's own key. If it passes and the
block still shows what the prose says it shows:

```bash
python3 $TC/toolchain_update_fix.py record --examples "$RUN_DIR/examples.yaml" --key "<key>" \
  --description "<what changed and why>" [--note-for-reviewer "<anything the reviewer should weigh>"]
```

which sets the verdict to `fixed` (`--confidence`, default 0.9), keeps
the diff for the reviewer, and appends the earlier first-pass analysis
to the reasoning rather than replacing it. (If writing the note makes
you realize the prose would have to change, that is the signal to
`revert` and pin instead.) If no simple fix works, put the block back
and leave the verdict at `failed` (the code example will be pinned):

```bash
python3 $TC/toolchain_update_fix.py revert --examples "$RUN_DIR/examples.yaml" --key "<key>"
```

Code examples that were already pinned and still differ under DUT may be
fixed too; a fixed one loses its pin at apply time.

This verdict is recorded for the human reviewer to see, not acted on
automatically — every code example still goes to a human regardless of
confidence (see README.md's "Where you come in" / PROCESS.md's "Judgment
calls" for why). If a human is running this RUNBOOK without an AI
session, skip straight to the review tool below; the verdict fields are
optional context, not a requirement.

**Run the GUI on the host machine, where the display is available.** It
needs a host Python virtual environment with PySide6 and PyYAML
installed. The VM's `/vagrant/venv` is used for compilation and
checking; it is not the GUI's Python environment.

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

Two fallbacks, in order, for when the GUI isn't wanted:

For these commands, `python3` must be a host Python with PyYAML
installed. The GUI venv above provides it too; use that venv's Python
when the system Python does not. The terminal tool itself does not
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

Keep going until nothing is left pending (each review tool reports how
many remain). A code example marked "needs investigation" stays pending
and comes back the next time a review tool runs, with the note that was
left; [step 10](#10-update-application-and-validation) refuses to run while any code example is pending. The
review tools skip recorded `ignored_diff`, `fixed`, and `failed`
decisions. Reopening one is described under
[Changing a saved decision](PROCESS.md#changing-a-saved-decision).

## 9. Update decision

**Goal**: Determine whether the reviewed failure percentage allows the
update to proceed.

Return to the VM shell, activate `/vagrant/venv`, change to `/vagrant`,
and source the run's `environment.sh` to restore the run variables if
necessary before this step.

`compare` ([step 7](#7-refdut-comparison)) counted every code example [step 8](#8-ai-analysis-and-human-review) resolves as
`failed` against the threshold, since nothing was decided yet at that
point. Bring `report.yaml` up to date with what review actually decided
before trusting its decision:

```bash
python3 $TC/toolchain_update_recompute_report.py \
  --report "$RUN_DIR/report.yaml" --examples "$RUN_DIR/examples.yaml"
```

Check `$RUN_DIR/report.yaml`'s `summary.decision`. If it says `abort`,
do not run [step 10](#10-update-application-and-validation). `toolchain.ini` should still match [step 5](#5-restoration-of-the-starting-setup)'s restored
state; revert the fix attempts from [step 8](#8-ai-analysis-and-human-review):

```bash
python3 $TC/toolchain_update_fix.py revert --examples "$RUN_DIR/examples.yaml" --all
sha256sum --quiet --check "$RUN_DIR/before.sha256"
python3 $TC/toolchain_update_preflight.py --toolchain-ini "$INI"
```

Read the revert output even when it exits zero: a block changed since
its fix was recorded is left untouched and reported as `not reverted`.
Check host `git status` as in [step 5](#5-restoration-of-the-starting-setup). An abort is complete only when the
starting content/configuration and REF links have been verified
restored; otherwise use [Recovery](#recovery) and report what remains unresolved.

If it says `proceed`, ensure nothing has changed since review and
recomputation, then continue. Any further edit to a checked fix requires
another check and review of the new text.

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

This is the step that actually changes `content/` and `toolchain.ini`,
applying pins, pin removals, the version bump (together with the VM's
default symlinks) and the confirmed `:class:` edits exactly as decided
in [steps 8-9](#8-ai-analysis-and-human-review). It refuses to run if any code example is still pending. A
newly pinned block that had a button gets `no_button` instead (the
checker only allows pins on `no_button` blocks) plus the class that
keeps the same check alive (`ada-run` for a `run_button`, and so on —
see PROCESS.md's "What a pin costs"); every such block is listed under
`applied.interactivity_lost` in `report.yaml` and printed at the end,
published and hidden ones told apart — it belongs in the final report
of [step 12](#12-final-report-and-vm-cleanup). A block whose pin is dropped gets the reverse treatment: its
equivalent classes become buttons again and are removed, and it is
listed under `applied.interactivity_restored`. The script exits non-zero
if any change could not be applied; the `applied.changes` entries with
`ok: false` say which, and nothing in [step 11](#11-toolchain-configuration-pruning) or [step 12](#12-final-report-and-vm-cleanup) should run before
that is understood.

If apply reports an error, some files may already have changed and DUT
may already be the VM's default toolchain. The script does not undo
completed changes when a later change fails. Stop and keep the report
and changed files so the result can be inspected. Follow [Recovery](#recovery) to
restore the starting state before trying again: running apply twice on
the same content can add the same version pins twice.

### Validation of applied content

Before pruning, inspect the complete host diff for `content/` and
`toolchain.ini` against the recorded starting state. A git diff may also
include edits that predate this run. Compare accepted fixes with the
text actually left in the files; an earlier passing check does not cover
later edits.

On the host, from the repository root with the run variables loaded as
in [step 8](#8-ai-analysis-and-human-review), save the changed ReST file list for the VM:

```bash
git diff --name-only HEAD -- content | sed -n '/\.rst$/p' > "$RUN_DIR/changed-rst.txt"
```

Reconcile this list with the saved starting files and the fix/apply
records. Include every file changed by this run, and distinguish those
changes from any pre-existing edits.

On the VM, from `/vagrant` in the activated venv, check every file on
that list in full, including later blocks of shared projects. Use the
column limit from its course's target in `frontend/Makefile` (50 for
Intro to Ada and Advanced Ada, 80 for the other course targets), and a
fresh output directory for each file or group:

```bash
python3 frontend/tests/compile_blocks.py --keep_files \
  --max-columns <course-limit> \
  --build-dir "$RUN_DIR/validation/<distinct-file-or-group>" \
  <whole-changed-rst-file-or-files>
python3 $TC/toolchain_update_preflight.py --toolchain-ini "$INI"
```

Inspect both command status and the resulting checker records. Every new
failure blocks pruning and cleanup; any accepted baseline failure must
match the record made after REF. Confirm that fixed code examples use
DUT and pinned code examples use their recorded versions. For repeated
identical blocks, also verify the project sources as described in
[step 7](#7-refdut-comparison): a fresh output directory does not prevent reuse
between occurrences within the same file.

If directive headers or options changed, also build the affected units
with Sphinx, using the normal frontend environment, to check their
formatting:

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

Keep only the default versions and versions still required by explicit
content pins. Do not carry unused older versions forward merely because
they were listed before this update.

```bash
python3 $TC/toolchain_update_prune_ini.py --toolchain-ini "$INI" --content-dir content
```

Inspect the resulting `toolchain.ini`. Every retained non-default
version must correspond to a remaining content pin whose need was
checked during review. If no pins remain, each tool's list should
contain only its default version. This step changes the configuration;
[step 12](#12-final-report-and-vm-cleanup) removes the unused installations.

## 12. Final report and VM cleanup

**Goal**: Present the final results and obtain the user's approval
before deleting unused toolchain versions from the epub VM.

Run a dry run of the cleanup first, so the report below can state
exactly what it would remove:

```bash
bash $TC/toolchain_update_vm_cleanup.sh
```

**Stop here and present the final report to whoever asked for this
update** before deleting anything: the policy decision
(`$RUN_DIR/report.yaml`'s `summary.decision`) and the separate result of
[step 10](#10-update-application-and-validation)'s final validation, the published/hidden pass-fail counts, which
code examples got a new or dropped pin, which kept one (`pin_retained`:
a pinned code example that still fails under DUT), which were fixed
instead, which lost their button and which got one back
(`interactivity_lost` and `interactivity_restored`), published or hidden
(`$RUN_DIR/report.yaml`'s `applied` section), and the toolchain versions
the dry run above says it would remove. Two things to say in that
report: every line number in `applied` is the one recorded *before* this
run's edits (an inserted `:class:` line or a fix moves later blocks;
`$RUN_DIR/line_shifts.yaml` has every shift); and a new pin names every
tool whose version differed between the runs (PROCESS.md's "What a pin
costs"), so a build or prove regression also pins gprbuild, which keeps
that gprbuild version installed. Ask explicitly whether they're ready
for the cleanup to run — this is the one point in the whole process
where stopping to ask genuinely matters, since it's the only step that
deletes something.

Once they say go ahead:

```bash
bash $TC/toolchain_update_vm_cleanup.sh --delete
```

## Recovery

**Goal**: Restore only this run's changes while preserving its evidence
and any unrelated edits.

Keep the run directory and its evidence. Stop all commands that read the
synced content before changing it on the host. In a VM login shell,
activate the venv, change to `/vagrant`, and source this run's saved
`environment.sh` to recover its REF/DUT versions.

- **Interrupted [steps 2–4](#2-removal-of-version-pins):** use [step 5](#5-restoration-of-the-starting-setup) to restore the pins and REF
  defaults when the manifest is complete. Verify the saved checksums,
  host status and preflight afterward. Do not continue with comparison
  until restoration and the run's coverage have been checked.
- **Missing/incomplete manifest or skipped restore:** the content may
  already be edited even when restore reports zero restored and zero
  skipped. Extract `before.tar.gz` into a separate recovery directory
  under the run directory, compare the affected files with it, and
  restore only the run's changes after checking for unrelated edits.
- **Abort with unreverted fixes, or failed apply:** compare the current
  files, report and edit ledger against the saved starting state. An
  apply failure can leave a mixture of completed and failed edits plus
  DUT as the default. Preserve that result for inspection before
  restoring affected files; do not simply run apply again.

To inspect the saved files without overwriting current content:

```bash
RECOVERY_DIR=$(mktemp -d "$RUN_DIR/recovery.XXXXXX")
tar -xzf "$RUN_DIR/before.tar.gz" -C "$RECOVERY_DIR"
```

After restoring content and configuration for a rollback, re-point the
live links explicitly to the saved REF versions and verify both halves:

```bash
python3 $TC/toolchain_update_set_default.py --toolchain-ini "$INI" \
  --gnat "$REF_GNAT" --gnatprove "$REF_GNATPROVE" --gprbuild "$REF_GPRBUILD"
sha256sum --quiet --check "$RUN_DIR/before.sha256"
python3 $TC/toolchain_update_preflight.py --toolchain-ini "$INI"
```

Also verify host status for added or removed files. Restore only the
changes made by this run and preserve unrelated edits. Toolchain removal
is a separate step after a successful update. If safe restoration is
unclear, stop and report the affected paths and remaining state to the
operator.
