# RUNBOOK

Exact, ordered steps for one GNAT toolchain update comparison. Written to be
followed literally — by a human, or by an AI session — without having to
infer anything beyond filling in the candidate version numbers. The
reasoning behind each step is in [README.md](README.md) and
[PROCESS.md](PROCESS.md); this file is only the procedure.

Run everything below on the **epub VM** (it has `gnat`, `gnatprove`, and
`gprbuild`; the web VM only has `gnat`), from inside the activated venv:

```bash
source /vagrant/venv/bin/activate
cd /vagrant
```

All paths below are relative to the repository root unless stated
otherwise. `TC=frontend/vm/toolchain_update` is used as shorthand. Run shell
scripts with `bash <script>` so they do not depend on executable
permissions.

## 0. Set up

```bash
TC=frontend/vm/toolchain_update
INI=frontend/python/rst_code_example_pipeline/src/rst_code_example_pipeline/data/toolchain.ini
export LEARN_VM_CACHE_GNAT=/vagrant_cache/gnat   # the shared download cache, as in the Vagrantfile
```

List what's available and get a proposed candidate version for each tool:

```bash
python3 $TC/toolchain_update_check_versions.py --toolchain-ini "$INI"
```

Confirm the proposal (normally the latest stable release of each tool) with
whoever asked for the update, or substitute a specific version they named,
then record both REF (whatever `toolchain.ini` already says) and DUT (the
confirmed candidate):

```bash
REF_GNAT=$(crudini --get "$INI" default_version gnat)
REF_GNATPROVE=$(crudini --get "$INI" default_version gnatprove)
REF_GPRBUILD=$(crudini --get "$INI" default_version gprbuild)

DUT_GNAT=<confirmed gnat version>
DUT_GNATPROVE=<confirmed gnatprove version>
DUT_GPRBUILD=<confirmed gprbuild version>

RUN_DIR="$TC/.runs/$(date +%Y-%m-%d_%H%M)"
mkdir -p "$RUN_DIR"
```

`RUN_DIR` lives inside this tool's own folder (`frontend/vm/toolchain_update/.runs/`,
ignored by git through the folder's `.gitignore`), which is under `frontend/`
-- the Vagrantfile only syncs `./frontend` and `./content` into the VM
(`config.vm.synced_folder '.', '/vagrant', disabled: true` disables syncing
the root itself). A run's output has to be inside one of the synced paths,
or it's stuck on the VM's own disk and invisible from the host -- which
matters because the review GUI (step 8) runs on the host, not the VM.

Make sure the candidate toolchain is actually installed before step 3:

```bash
bash $TC/../vm_cache_gnat_install.sh gnat "$DUT_GNAT"
bash $TC/../vm_cache_gnat_install.sh gnatprove "$DUT_GNATPROVE"
bash $TC/../vm_cache_gnat_install.sh gprbuild "$DUT_GPRBUILD"
```

## 1. Run REF

Respects whatever pins exist today — this is what's actually published.
The script first checks that the compiler on `PATH` is the one
`toolchain.ini` names and stops if not; then it runs `make -k` (so one
failing course doesn't hide the others), records make's exit status in
`$RUN_DIR/ref.run.yaml` rather than stopping on it, and moves
`dist/test_output` into `$RUN_DIR/ref/`. Note that the `make cleanall` it
runs first deletes all of `frontend/dist/`, including any local website
build.

```bash
bash $TC/toolchain_update_run.sh ref --run-dir "$RUN_DIR"
```

## 2. Unpin every example

```bash
python3 $TC/toolchain_update_unpin.py \
  --content-dir content \
  --manifest "$RUN_DIR/unpin_manifest.yaml"
```

## 3. Switch to the candidate toolchain

This changes `[default_version]` in `toolchain.ini` *and* re-points the
`/opt/ada/default/<tool>` symlinks the VM's `PATH` goes through for every
unpinned block. Editing the `.ini` alone would leave the DUT run compiling
with the REF toolchain.

```bash
python3 $TC/toolchain_update_set_default.py --toolchain-ini "$INI" \
  --gnat "$DUT_GNAT" --gnatprove "$DUT_GNATPROVE" --gprbuild "$DUT_GPRBUILD"
```

## 4. Run DUT

```bash
bash $TC/toolchain_update_run.sh dut --run-dir "$RUN_DIR"
```

## 5. Restore

Undo steps 2 and 3 — both were only provisional, to produce a clean DUT run.
This puts the pins back and switches `toolchain.ini` and the default
symlinks back to REF.

```bash
python3 $TC/toolchain_update_restore.py \
  --manifest "$RUN_DIR/unpin_manifest.yaml" \
  --toolchain-ini "$INI" \
  --ref-gnat "$REF_GNAT" --ref-gnatprove "$REF_GNATPROVE" --ref-gprbuild "$REF_GPRBUILD"
```

Confirm `content/` and `toolchain.ini` are back to their starting state
(`git status` should show nothing from steps 2–4 left over; the `.ini` is
edited value by value, so a clean restore leaves no diff) before
continuing. Run that `git status` on the host: `/vagrant` on the VM is a
pair of synced folders, not a git checkout.

## 6. Lint for variable-output candidates

Independent of this specific update, but worth running alongside it — flags
blocks that may need (or no longer need) the `ada-run-expect-variable-output`
class.

```bash
python3 $TC/toolchain_update_lint_variable_output.py \
  --content-dir content \
  --out "$RUN_DIR/variable_output_candidates.yaml"
```

Review the findings and edit `$RUN_DIR/variable_output_candidates.yaml`
directly: for each real candidate, set `confirmed: true` (or `false` to
reject it). Leave `confirmed: null` on anything not worth acting on; it
will be skipped. This file is passed to `apply` in step 10, which is where
the `:class:` edits themselves actually happen -- the class only records
*that* an example's output varies; *what* varies in a given comparison is
decided fresh at review time (step 8), not stored anywhere.

## 7. Compare

```bash
python3 $TC/toolchain_update_compare.py \
  --ref-dir "$RUN_DIR/ref" --dut-dir "$RUN_DIR/dut" \
  --report "$RUN_DIR/report.yaml" --examples "$RUN_DIR/examples.yaml" \
  --content-dir content
```

Every example whose output isn't bit-exact is escalated here -- there's no
automatic pass for an obviously-benign difference (a pointer address, a
random number) at this step; that judgment happens in step 8. If `compare`
warns that many blocks appear on only one side, one of the runs was
probably cut short: check `$RUN_DIR/ref.run.yaml`, `dut.run.yaml` and the
make logs before going on. Otherwise move on to step 8 for every example
this reports as needing review.

## 8. Render a first-pass verdict, then review

Every example `compare` couldn't resolve gets a `judgment` block in
`examples.yaml` with `ai_verdict`/`ai_confidence`/`ai_reasoning` left
`null` -- `compare` deliberately doesn't fill these in itself (see its own
docstring). If an AI session is running this RUNBOOK, this is where it
fills them in: for each example with `disposition: escalated_to_human` and
`ai_verdict: null`, read its `failed_stages` and each differing stage's
`residual_diff`, its `classes` (an `ada-expect-compile-error` or
`ada-expect-prove-error` block is *meant* to fail that stage, so a DUT
that newly succeeds there is the regression), its `ref_toolchain`/
`dut_toolchain` (which versions each side actually ran under; a `selected`
entry means a pin), its `expect_variable_output` flag, and the referenced
ref/dut logs under `$RUN_DIR`, then record the verdict (this writes
`examples.yaml` the same atomic way every other script does; don't edit
the file by hand):

```bash
python3 $TC/toolchain_update_fix.py verdict --examples "$RUN_DIR/examples.yaml" --key "<key>" \
  --verdict ignored_diff|failed --confidence <0.0-1.0> \
  --reasoning "<short, concrete: what was compared, what matched, what didn't>"
```

With more than a handful of examples, write the verdicts to a JSON file
(`{"<key>": {"verdict": ..., "confidence": ..., "reasoning": ...}, ...}`)
and record them in one go with `verdict --examples ... --batch <file>`;
it spares quoting every reasoning text on a command line.

A note on line numbers: the key is the `.. code::` directive's line; the
make log and the checker's `ERROR at <file>:<line>` name the block's last
option line instead, which is one below the directive for a block with a
`:class:` line.

For a pinned block, "REF" means the version it was pinned to, not the old
default (`ref_toolchain` shows `selected`). A pinned block decided
`ignored_diff` (or `fixed`) loses its pin at apply time -- that is the
point of running it unpinned under the candidate.

Start from the record's `change_kind`, which says how the checker's own
pass/fail verdict moved between the sides (the checker already accounts
for what a block expects, so an `ada-expect-compile-error` block whose
build newly *succeeds* counts as failing):

- `output_differs`: the checker is satisfied on both sides; judge the
  output (addresses, random values, reworded messages are benign). Read
  the DUT log even so: an `ada-expect-compile-error` block is satisfied
  by *any* build failure, including a compiler crash ("GNAT BUG
  DETECTED"), which is a `failed`, not a benign difference.
- `regression`: passed under REF, fails under DUT; fix the example or let
  it be pinned (next paragraphs).
- `improvement`: failed under REF, passes under DUT. The example was
  broken as published, or pinned for a failure the candidate no longer
  has, and works now. The verdict is normally `ignored_diff` -- the example
  passes from now on, and a pin it had is dropped at apply time -- with
  `ai_reasoning` saying so. The exception is prose that describes the old
  failure: then say that in the reasoning, since only a content author can
  decide what the example should show.
- `still_failing`: fails on both sides, only the failure's output differs;
  usually `ignored_diff` (nothing changes for the reader), and worth a
  sentence in the reasoning so the broken example gets noticed.

Then, for every example whose verdict is `failed`, try to **fix the example
before leaving it to be pinned** (PROCESS.md's "Fixing instead of
pinning"): read the DUT log and the block's source, and if the cause is a
simple one in the example's code (the candidate is stricter about something
the example gets slightly wrong, a construct whose syntax changed between
compiler versions, a missing named association), change the code block --
only the block, not the prose around it -- and check it, on the VM:

```bash
python3 $TC/toolchain_update_fix.py snapshot --examples "$RUN_DIR/examples.yaml" --key "<key>"
#   ... edit the block in content/ ...
python3 $TC/toolchain_update_fix.py check --examples "$RUN_DIR/examples.yaml" --key "<key>" \
  --toolchain-ini "$INI" --dut-gnat "$DUT_GNAT" --dut-gnatprove "$DUT_GNATPROVE" --dut-gprbuild "$DUT_GPRBUILD"
```

Find the block that actually holds the faulty code first: the make log's
`.rst:line` names the block the checker was running, which for a project
built from several blocks is its *last* block, while the error's file name
(`<unit>.ads:15:32` in the residual diff) says which block declares that
unit. Snapshot that block (`--block-line`, below), not the one the log
names.

Before any of that, decide whether a fix is allowed at all: it is not when
the example's point is a diagnostic the candidate no longer reports, when
the prose would have to change to stay true, or when the change would alter
what the example shows (PROCESS.md's "Fixing instead of pinning" lists the
cases). Then the verdict stays `failed` -- the example is pinned to the
older toolchain, exactly as published -- and `ai_reasoning` says what a
content author would have to decide. Never edit prose.

`check` runs the pipeline's own checker on the example's block with the
candidate toolchain -- on a scratch copy of the file holding that block
and the earlier blocks of the same project it is built from -- and prints
its logs. It applies the course's line-width limit from the Makefile (50
columns for Intro to Ada and Advanced Ada, 80 for the others) and prints
which, so a fix that compiles can still fail on a line that is too long;
wrap it and check again. It leaves `toolchain.ini` and the VM's links alone.
When the faulty code is in an earlier block of the same project (the error
names a file that block declares), snapshot *that* block instead with
`--block-line <its directive line, as in the committed file>`; the check is
still run on the example's own key. If it passes and the block still shows what the prose
says it shows:

```bash
python3 $TC/toolchain_update_fix.py record --examples "$RUN_DIR/examples.yaml" --key "<key>" \
  --description "<what changed and why>" [--note-for-reviewer "<anything the reviewer should weigh>"]
```

which sets the verdict to `fixed` (`--confidence`, default 0.9), keeps the
diff for the reviewer, and appends the earlier first-pass analysis to the
reasoning rather than replacing it. (If
writing the note makes you realize the prose would have to change, that is
the signal to `revert` and pin instead.) If
no simple fix works, put the block back and leave the verdict at `failed`
(the example will be pinned):

```bash
python3 $TC/toolchain_update_fix.py revert --examples "$RUN_DIR/examples.yaml" --key "<key>"
```

Examples that were already pinned and still differ under the candidate are
candidates for a fix too; a fixed one loses its pin at apply time.

This verdict is recorded for the human reviewer to see, not acted on
automatically -- every example still goes to a human regardless of
confidence (see README.md's "Where you come in" / PROCESS.md's "Judgment
calls" for why). If a human is running this RUNBOOK without an AI session,
skip straight to the review tool below; the verdict fields are optional
context, not a requirement.

**Run the review tool on your own machine, not the VM** -- it needs a
display, which a plain SSH session into the epub VM doesn't have, and
`examples.yaml`/the logs it points at are already visible from the host (see
step 0's note on `RUN_DIR`). The GUI is the primary tool:

```bash
python3 -m venv frontend/vm/toolchain_update/.venv   # one-time
frontend/vm/toolchain_update/.venv/bin/pip install \
  -r frontend/vm/toolchain_update/requirements-gui.txt   # one-time
frontend/vm/toolchain_update/.venv/bin/python3 \
  frontend/vm/toolchain_update/toolchain_update_review_gui.py \
  --examples "$RUN_DIR/examples.yaml"
```

Two fallbacks, in order, for when the GUI isn't wanted:

```bash
# Launches meld (or --diff-tool tkdiff, vimdiff, ...) per example, asks for
# the decision on the terminal.
python3 frontend/vm/toolchain_update/toolchain_update_review_difftool.py \
  --examples "$RUN_DIR/examples.yaml" --reviewer "<your name>"

# Plain terminal text, no highlighting, nothing extra to install -- the
# last resort.
python3 frontend/vm/toolchain_update/toolchain_update_review.py \
  --examples "$RUN_DIR/examples.yaml" --reviewer "<your name>"
```

Keep going until nothing is left pending (each review tool reports how many
remain). An example marked "needs investigation" stays pending and comes
back the next time a review tool runs, with the note that was left; step
10 refuses to run while any example is pending. A recorded `ignored_diff`
or `failed` is final as far as the tools go; to change one, edit
`examples.yaml` by hand.

## 9. Recompute the decision, then check it

`compare` (step 7) counted every example step 8 resolves as `failed`
against the threshold, since nothing was decided yet at that point. Bring
`report.yaml` up to date with what review actually decided before trusting
its decision:

```bash
python3 $TC/toolchain_update_recompute_report.py \
  --report "$RUN_DIR/report.yaml" --examples "$RUN_DIR/examples.yaml"
```

Check `$RUN_DIR/report.yaml`'s `summary.decision`. If it says `abort`, stop
here — do not run step 10. `toolchain.ini` has not changed since step 5's
restore; the only thing in `content/` that may have is a fix recorded in
step 8, so revert them all, and an abort leaves no trace, as required:

```bash
python3 $TC/toolchain_update_fix.py revert --examples "$RUN_DIR/examples.yaml" --all
```

If it says `proceed`, continue.

## 10. Apply

```bash
python3 $TC/toolchain_update_apply.py \
  --report "$RUN_DIR/report.yaml" --examples "$RUN_DIR/examples.yaml" \
  --unpin-manifest "$RUN_DIR/unpin_manifest.yaml" \
  --toolchain-ini "$INI" \
  --dut-gnat "$DUT_GNAT" --dut-gnatprove "$DUT_GNATPROVE" --dut-gprbuild "$DUT_GPRBUILD" \
  --ref-gnat "$REF_GNAT" --ref-gnatprove "$REF_GNATPROVE" --ref-gprbuild "$REF_GPRBUILD" \
  --variable-output-candidates "$RUN_DIR/variable_output_candidates.yaml"
```

This is the step that actually changes `content/` and `toolchain.ini`, applying
pins, pin removals, the version bump (together with the VM's default
symlinks) and the confirmed `:class:` edits exactly as decided in steps
8-9. It refuses to run if any example is still pending. A newly pinned
block that had a button gets `no_button` instead (the checker only allows
pins on `no_button` blocks) plus the class that keeps the same check alive
(`ada-run` for a `run_button`, and so on -- see PROCESS.md's "What a pin
costs"); every such block is listed under `applied.interactivity_lost` in
`report.yaml` and printed at the end, published and hidden ones told apart
-- it belongs in the final report of step 12. A block whose pin is dropped
gets the reverse treatment: its equivalent classes become buttons again
and are removed, and it is listed under `applied.interactivity_restored`. The script exits non-zero if
any change could not be applied; the `applied.changes` entries with
`ok: false` say which, and nothing in step 11 or 12 should run before that
is understood.

## 11. Prune the toolchain list

```bash
python3 $TC/toolchain_update_prune_ini.py --toolchain-ini "$INI" --content-dir content
```

## 12. Present the report, then clean up the VM

Run a dry run of the cleanup first, so the report below can state exactly
what it would remove:

```bash
bash $TC/toolchain_update_vm_cleanup.sh
```

**Stop here and present the final report to whoever asked for this update**
before deleting anything: whether the update succeeded (`$RUN_DIR/report.yaml`'s
`summary.decision`), the published/hidden pass-fail counts, which examples
got a new or dropped pin, which kept one (`pin_retained`: a pinned example
that still fails under the candidate), which were fixed instead, which
lost their button and which got one back (`interactivity_lost` and
`interactivity_restored`), published or hidden (`$RUN_DIR/report.yaml`'s
`applied` section), and the toolchain versions the dry run above says it would
remove. Two things to say in that report: every line number in `applied`
is the one recorded *before* this run's edits (an inserted `:class:` line
or a fix moves later blocks; `$RUN_DIR/line_shifts.yaml` has every shift);
and a new pin names every tool whose version differed between the runs
(PROCESS.md's "What a pin costs"), so a build or prove regression also
pins gprbuild, which keeps that gprbuild version installed. Ask explicitly whether they're ready for the cleanup to run --
this is the one point in the whole process where stopping to ask genuinely
matters, since it's the only step that deletes something.

Once they say go ahead:

```bash
bash $TC/toolchain_update_vm_cleanup.sh --delete
```
