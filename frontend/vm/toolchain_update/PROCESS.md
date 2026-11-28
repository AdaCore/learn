# Toolchain update policy

This document explains when we can fix a code block, when we must keep
it on an older toolchain, and when we can go ahead with an update.
[README.md](README.md) describes the workflow, and
[RUNBOOK.md](RUNBOOK.md) gives the exact commands.

## What happens to each code example

We compare the current toolchain with a proposed replacement to find out
what would change. REF is the current setup, including any version pins.
DUT is the set of toolchain versions selected for this update. A REF run
tests the current setup; a DUT run tests the selected versions.

### Matching output

If REF and DUT produced the same logs and their text matches, the
comparison script marks the code example as `pass`.

Both runs may still have failed in the same way. Therefore, we check the
results from the pipeline's checker as well, as described in
[runbook step 7](RUNBOOK.md#7-refdut-comparison).

### Output differences

If the output differs, a reviewer must decide whether the change is
acceptable. Even a difference that looks harmless must be reviewed.

- The code example may still work as intended.
    - Printed addresses or random numbers can change while the code
      example still behaves as intended.
    - The reviewer can accept such a difference as `ignored_diff`.
- The code example may no longer work as the surrounding text describes.
  This is a regression.
    - The AI first tries a small
      [code-only fix](#fixing-instead-of-pinning) if the code example
      still shows what the surrounding text explains.
    - If no such fix works, the code example gets or keeps a
      [pin](#existing-pins) to an older toolchain that gives the
      required result.

### Existing pins

A pin makes a code block use a particular tool version instead of the
default. We specify it with `gnat=`, `gnatprove=`, or `gprbuild=` in the
code block's directive.

For example, this code block header selects GNAT 15.1.0-2:

```rst
.. code:: ada no_button gnat=15.1.0-2 project=Example
    :class: ada-compile
```

The checker compiles the code that follows this header with GNAT
15.1.0-2, even if the default is another version. `no_button` means that
the code block has no interactive website button; `ada-compile` keeps
its automated compilation check enabled.
[What a pin costs](#what-a-pin-costs) explains these settings in more
detail.

The [reviewer decides](#judgment-calls) whether the code example needs a
pin. A code example may no longer need its old pin if it works with DUT.
The REF run uses the pinned version. Before the DUT run, the pins are
temporarily removed so that each code example uses DUT.

When [applying the update](RUNBOOK.md#10-update-application-and-validation) — i.e. after we've
checked the REF/DUT results for all code examples, resolved every review
decision, and confirmed that the update can proceed — the apply script:

- Attempts to remove the pin when the logs match, the reviewer accepts
  a benign difference (`ignored_diff`), or the reviewer accepts a checked
  fix (`fixed`). Removal requires the directive and body to match the
  unpin manifest. See [the apply checks](RUNBOOK.md#applied-changes).
- Keeps the pin when the code example still fails under DUT (`failed`).
  It lists this result in the report as `pin_retained`.

Even if the logs match, we check the checker results as described under
[Matching output](#matching-output).

### Code examples that now work

When the stage logs differ and a code example failed its checks under
REF but passes them under DUT, the comparison script sets
`change_kind: improvement`. It reads the checker outcomes from
`block_checks.json`. If the logs match, the comparison marks the example
as `pass` without a review entry. We inspect its checker outcomes as
described in [Checker results](RUNBOOK.md#checker-results).

Some published code examples already fail their checks, including code
examples in hidden content. DUT may fix those failures. It may also let
us remove pins that were needed for an older compiler problem.

The checker takes expected failures into account. For example, an
`ada-expect-compile-error` block is expected to produce a compiler
error. If DUT compiles it successfully, the expected-error check fails
because the compiler did not report the expected error.

A reviewer assesses a logged improvement like any other difference.
The usual decision is `ignored_diff`, so the code example can use DUT
and lose any pin it no longer needs. If the prose describes the old
failure, a content author must decide how to change the code block and
its explanation.

## Fixing instead of pinning

A small change to a code block may let its code example run with the new
default toolchain. We can make that change only if the code example
still teaches the same thing and the surrounding explanation is still
correct. If it would change what the code example teaches, we must keep
it on an older toolchain.

### Acceptable changes

An acceptable fix changes only the code block. We leave the surrounding
prose as it is, so it must still describe the changed code correctly.
The code must still show the construct or idiom that the text explains.

If the code example is built from several code blocks, the faulty code
may be in an earlier block of the same project. We can fix that block
while keeping what the code example teaches and its surrounding prose
unchanged.

For example, a fix may:

- Use a named association where one is required.
- Move a declaration into a package so that a function is a primitive,
  while still showing what the surrounding text describes.
- Initialize a variable when that agrees with the existing explanation.

### When a code block must keep a pin

Sometimes DUT changes the code example's result, and a content author
must decide how to change the code block and its explanation. Until
then, we use a pin to keep the code example working with the older
toolchain. This applies when:

- The code example shows an error or message that DUT no longer reports.
    - This includes compile errors, flow or proof messages, and runtime
      failures described in the surrounding text.
    - Adding a different mistake to get another error would change the
      point of the code example.
- The fix would make the explanation incorrect.
    - The text may name a construct or declaration location that the fix
      changes.
    - The text may quote or paraphrase a diagnostic that would change.
- The fix would change what the code example teaches.
    - It may add an annotation that the surrounding text doesn't
      explain.
    - It may replace the construct or idiom that the code example is
      meant to show.

In these cases, we leave the published code block as it is. The fix note
or review note explains what a content author needs to decide.

### Checking and recording a fix

A reviewer needs to see the original code, the proposed fix, and a check
showing that the fix works with DUT. We also need the original code so
that we can put it back if the reviewer rejects the fix.

The [fix script](toolchain_update_fix.py) saves this information in
`examples.yaml`:

- `snapshot` saves the block's original text before any edit.
- `check` runs the pipeline's checker under DUT.
    - The check includes the earlier blocks needed by the same project.
    - If the fix fails the check, we put the original code back and use
      a pin.
- `record` saves the fixed text, its diff, and the successful check
  result, then sets the proposed verdict to `fixed`.

We check the fix with DUT only for these reasons:

- If the update goes ahead, DUT becomes the default and runs the fixed
  code example.
- If the update is rejected, we put the original code back along with
  the other starting files and settings.

[Runbook step 8](RUNBOOK.md#8-ai-analysis-and-human-review)
gives the commands. It also explains how to check a code example that
uses code from earlier blocks.

### Accepted, rejected, and aborted fixes

Even if a fix passes its check, the reviewer must decide whether to keep
it. The apply script then keeps or reverts the fix as follows:

- If the reviewer chooses `fixed`, the apply script keeps the checked
  change and attempts to remove any older-toolchain pin.
    - A fix to the pinned block's body changes the checksum used by
      the removal check, so apply reports a failed change for that pin.
      See [Application failures](RUNBOOK.md#application-failures).
- If the reviewer chooses another final decision, the apply script
  attempts to put back the original code before applying that decision.
    - If the code no longer matches the saved fix, apply reports a
      failed revert and can continue applying other edits. See
      [Application failures](RUNBOOK.md#application-failures).
- If the entire update is aborted, we put back the original code for
  every attempted fix.
  [Runbook step 9](RUNBOOK.md#9-update-decision)
  explains how to verify restoration.

## What a pin costs

If we pin a code example, we must keep the older toolchain installed.
The code example may also lose its interactive website buttons. We must
keep its automated checks enabled so that it continues to be tested.

### Which tool versions are pinned

A build or proof failure doesn't tell us which changed tool caused the
problem. The apply script therefore pins every tool whose version
changed between REF and DUT. It uses the versions that REF actually ran.
This can keep a GPRbuild version installed as well as GNAT or GNATprove.

If the report doesn't say which tools changed, the
[apply script](toolchain_update_apply.py) pins all three tools to the
REF default versions. It doesn't guess which tool caused the failure.

### Keeping automated checks enabled

The website can run code examples only with the default toolchain. A
pinned block must therefore use `no_button`.

If we simply replace a button with `no_button`, the checker stops
running the check that the button requested. To keep that check enabled,
the apply script adds the corresponding class:

| Removed button | Class that keeps the same check enabled |
| --- | --- |
| `run_button` | `ada-run` |
| `compile_button` | `ada-compile` |
| `prove_button` | `ada-prove` |
| `prove_flow_button` | `ada-prove-flow` |
| `prove_flow_report_all_button` | `ada-prove-flow-report-all` |
| `prove_report_all_button` | `ada-prove-report-all` |

The test suite still builds, runs, or proves the code example, but
readers can no longer start that action from a button on the website.

### Restoring buttons and reporting changes

If a code example no longer needs its pin, it can use the website's
default toolchain again. The apply script turns the classes listed above
back into buttons and removes those classes. If the block has none of
those classes, the script leaves `no_button` in place.

The final report must show which code examples lost their buttons and
which got them back:

- `report.yaml` lists interactivity changes under `applied`.
    - `interactivity_lost` lists code examples whose buttons were
      removed.
    - `interactivity_restored` lists code examples whose buttons
      returned.
    - Each entry says whether the code example is published or hidden.
- The apply script also prints these lists.
- [Runbook step 12](RUNBOOK.md#12-final-report-and-vm-cleanup)
  requires both lists in the report presented before cleanup.

## The variable-output class

Some code examples print values that change from one run to the next.
The author can add the `ada-run-expect-variable-output` class to tell
the reviewer to expect this.

- For example, printed addresses, random numbers, and clock readings may
  change between runs.
- The class doesn't say which differences are acceptable. The reviewer
  still needs to look at each difference and decide whether to accept
  it.

The pipeline itself doesn't act on this class. The comparison script
saves it as `expect_variable_output`, and the review tools show it to
the reviewer. Every difference still needs
[human review](#judgment-calls).

The [variable-output linter](toolchain_update_lint_variable_output.py)
finds blocks that may need this class. We review its suggestions as
described in
[runbook step 6](RUNBOOK.md#6-variable-output-annotations).

## Threshold

If too many published code examples still fail after review, we abort
the update. The threshold sets the highest failure percentage we allow.

### Which code examples count

We count published and hidden code examples separately because only
published code examples affect the update decision:

- We use the published code examples to calculate the failure
  percentage.
- The report lists hidden code examples separately; they don't count
  toward the threshold.

The `--threshold-percent` option sets the limit. The default is 10%.
See the [comparison script](toolchain_update_compare.py).

### When the decision is valid

When the comparison script first runs, it counts every difference as a
failure. A reviewer may later accept a difference or a fix, so we must
recalculate the failure percentage after review.

- The [report script](toolchain_update_recompute_report.py) recalculates
  the percentage and updates the decision in the report.
- If a code example is marked `needs_investigation`, it still counts as
  a failure.
- If any code example is undecided or marked `needs_investigation`, the
  apply script refuses to run, even if the failure percentage is within
  the threshold.

### If the update is rejected

If the update is rejected, we skip the apply step. We put back the
original code for any attempted fixes and restore the starting content,
configuration, and toolchain links. We then check that they match the
saved starting state. The commands for restoring and checking them are
in [runbook step 9](RUNBOOK.md#9-update-decision).

## Judgment calls

A reviewer must decide what to do with every output difference. The AI
suggests a verdict and explains why. You make the final decision,
however confident the AI is.

### Review decisions

Your decision tells the apply script what to do with the code example.
The reviewer has four choices:

| Decision | Meaning | What the apply script does |
| --- | --- | --- |
| `ignored_diff` | You accept the difference. | Uses DUT and attempts to remove any pin for this block. |
| `fixed` | You accept the checked fix. | Keeps the changed code and attempts to remove any pin for this block. |
| `failed` | The code example doesn't give the expected result under DUT. | Attempts to restore the original code if there is a saved fix, then adds or keeps a pin. |
| `needs_investigation` | You need to investigate before deciding. | Refuses to apply the update while the code example is pending. |

Pin removal is subject to the [apply checks](RUNBOOK.md#applied-changes).
Choose `fixed` after `record` has saved the change and its successful DUT
check. A snapshot alone can make `fixed` available. See
[Human review](RUNBOOK.md#human-review). If you leave a code example
pending, the tools show it again with your saved notes the next time
you review the results.

### Changing a saved decision

Sometimes we need to revisit a decision. What happens when we rerun a
script depends on which decision we want to change:

| Script | What rerunning it does |
| --- | --- |
| The [review tools](#review-tools) | Show code examples that are still pending, including those marked `needs_investigation`. They skip finalized human decisions. |
| The [fix script](toolchain_update_fix.py)'s `verdict` command | Changes the AI's proposed verdict, confidence, and reasoning. It does not change the human decision. |
| The [report script](toolchain_update_recompute_report.py) | Recalculates the overall proceed/abort decision from the saved review results. It does not change individual review decisions. |

Before applying the update, we can put a finalized code example back
into review by setting its `judgment.human_review.decision` to `null` and
its `status` to `failed` in `examples.yaml`. A review tool then shows it
again. (The current tools have no command-line option to make this reset.)

After the new review decision is saved, we rerun the report script so
that the update decision uses the changed result.

### Evidence available to the reviewer

An error may be the result the code example is supposed to produce. To
decide whether a run is correct, we look at which tool versions ran and
what result the code example is supposed to produce. The comparison
script saves this information in `examples.yaml`:

| Information | What it tells the reviewer |
| --- | --- |
| `ref_toolchain` and `dut_toolchain` | Which tool versions each run used, including any pin in REF. |
| `classes` | Which checks the block requests and which failures it expects, such as `ada-expect-compile-error`. |
| `ref_check_ok` and `dut_check_ok` | Whether each run passed the requested checks, including checks for expected errors. |
| `change_kind` | Whether the code example started passing, started failing, kept failing, or passed with different output. It is `unknown` if a checker result is missing. |
| `failed_stages` and `diffs` | Which stages have different logs and what changed in each one. |
| `expect_variable_output` | Whether the author marked the output as variable. |

For example, if a build failed under REF but succeeds under DUT, its
logs differ, so the stage is marked `differs`. See how comparison
describes each case in [Comparison records](RUNBOOK.md#comparison-records).

### Review tools

The three review tools show the same comparison data and save the same
decisions. They differ in how they display the logs. All run on your own
machine:

- The [GUI](toolchain_update_review_gui.py) is the primary interface.
- The [external diff viewer](toolchain_update_review_difftool.py)
  launches tools such as meld or tkdiff if you don't want to install the
  GUI toolkit.
- The [terminal interface](toolchain_update_review.py) provides plain
  text as a fallback.

The README's
[review section](README.md#decide-how-to-handle-differences) explains
your role, and its [prerequisites](README.md#prerequisites) explain the
GUI setup.

### Differences are judged afresh

We check the logs again for each update, even if a difference looks
familiar or the code example has the variable-output class. There is no
saved list of patterns that the comparison script can ignore
automatically.

## Checking for a newer version

The DUT versions must be able to run on the VM. By default, we use the
latest stable version of each tool. The
[version script](toolchain_update_check_versions.py) reads the
[GNAT-FSF-builds releases](https://github.com/alire-project/GNAT-FSF-builds/releases)
and proposes the latest stable GNAT, GNATprove, and GPRbuild versions.

It excludes:

- Drafts and pre-releases.
    - Release candidates (`-rc` tags) are excluded.
    - Snapshots are excluded.
- Releases without an `x86_64-linux` build.

The [fetch script](../vm_cache_gnat_fetch.sh) downloads a release, and
the [install script](../vm_cache_gnat_install.sh) installs it on the VM.

## Switching the default

When we change the default toolchain, we change both the configuration
and the VM's links. If we change only the configuration, the VM may
still run the old compiler even though the configuration names DUT.

Two settings must be updated together:

- The `[default_version]` entries in `toolchain.ini` tell the Python
  pipeline which versions to use.
- For blocks without a pin, the VM finds the tools through the
  `/opt/ada/default/<tool>` links on `PATH`.

Provisioning creates the links when the VM is first set up. When we
switch to DUT, return to REF, or apply the update, we use the
[default-setting script](toolchain_update_set_default.py). It changes
both the configuration and the links.

Each test run starts with the
[preflight check](toolchain_update_preflight.py), which refuses to run
if the compiler on `PATH` is not the one `toolchain.ini` names.

## Shrinking the toolchain list

After the update has been applied and checked, we keep only the default
versions and those that code examples still need. We first remove unused
versions from the configuration. Deleting their installed files needs a
separate approval.

### Configuration pruning

The update may still need some of the listed versions. We keep a version
if:

- It is the current default for its tool; or
- At least one code example still pins it.

The [pruning script](toolchain_update_prune_ini.py) removes the unused
versions from the `[toolchains]` entries in `toolchain.ini`. It changes
the configuration but leaves the installed files in place.

### Installed toolchain removal

Before deleting any installed versions, we show the final report to the
user and ask for approval. The report must list exactly which versions
would be removed; see
[runbook step 12](RUNBOOK.md#12-final-report-and-vm-cleanup).

The [cleanup script](toolchain_update_vm_cleanup.sh) reads the version
lists in the configuration and finds installed versions that are no
longer listed.

- A dry run lists the proposed removals without deleting them.
- Before deleting anything, the script checks the entire removal list.
    - If a `default` or `selected` link still points to a version on
      that list, the script stops and reports the conflict.
    - The script removes nothing until the conflict is resolved.

After approval, the script can remove these unused toolchain versions
from the epub VM.
