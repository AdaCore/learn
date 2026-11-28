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

If the REF and DUT log files are bit-identical, the output hasn't
changed. The comparison script marks the code example as `pass`.

Both runs may still have failed in the same way. Therefore, we check the
results from the pipeline's checker as well, as described in
[runbook step 7](RUNBOOK.md#7-compare).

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

When [applying the update](RUNBOOK.md#10-apply) — i.e. after we've
checked the REF/DUT results for all code examples, resolved every review
decision, and confirmed that the update can proceed — the apply script:

- Removes the pin when the logs match, the reviewer accepts a benign
  difference (`ignored_diff`), or a checked fix is accepted (`fixed`).
- Keeps the pin when the code example still fails under DUT (`failed`).
  It lists this result in the report as `pin_retained`.

Even if the logs match, we check the checker results as described under
[Matching output](#matching-output).

### Code examples that now work

If a code example failed its checks under REF but passes them under DUT,
the comparison script calls this an improvement
(`change_kind: improvement`). It gets the checker results from
`block_checks.json`.

Some published code examples already fail their checks, including code
examples in hidden content. DUT may fix those failures. It may also let
us remove pins that were needed for an older compiler problem.

The checker takes expected failures into account. For example, an
`ada-expect-compile-error` block is expected to produce a compiler
error. If DUT compiles it successfully, the expected-error check fails
because the compiler did not report the expected error.

A reviewer must check improvements too. The usual decision is
`ignored_diff`, so the code example can use DUT and lose any pin it no
longer needs. If the prose describes the old failure, a content author
must decide how to change the code block and its explanation.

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

[Runbook step 8](RUNBOOK.md#8-render-a-first-pass-verdict-then-review)
gives the commands. It also explains how to check a code example that
uses code from earlier blocks.

### Accepted, rejected, and aborted fixes

Even if a fix passes its check, the reviewer must decide whether to keep
it. The apply script then keeps or reverts the fix as follows:

- If the reviewer chooses `fixed`, the apply script keeps the checked
  change and removes any older-toolchain pin.
- If the reviewer chooses another final decision, the apply script puts
  the original code back before applying that decision.
- If the entire update is aborted, we put back the original code for
  every attempted fix.
  [Runbook step 9](RUNBOOK.md#9-recompute-the-decision-then-check-it)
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
- [Runbook step 12](RUNBOOK.md#12-present-the-report-then-clean-up-the-vm)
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
[runbook step 6](RUNBOOK.md#6-lint-for-variable-output-suggestions).

## Threshold

The comparison is bounded by a threshold: if too many published code examples
fail, the update is aborted outright — no `toolchain.ini` change, no
`content/` change, nothing applied. That threshold lives at
`toolchain_update_compare.py`'s `--threshold-percent` option; run the
script with `--help` to see the current default. Hidden content is
reported separately and doesn't count toward it.

`toolchain_update_compare.py` itself counts every unresolved difference as
a failure, since nothing has been decided about it yet at that point.
`toolchain_update_recompute_report.py`, run once judgment calls are made
(see below), brings the threshold check up to date with what was actually
decided — check the decision only after running it. A code example parked as
"needs investigation" keeps counting as a failure until it is decided, and
the apply step refuses to run while any code example is undecided or parked.

## Judgment calls

Every difference gets an AI first-pass verdict and confidence score.
Regardless of that confidence, though, it's always sent on to a human for
the final call. Three tools can do this, all run on your own machine rather
than the VM: `toolchain_update_review_gui.py` (the primary one),
`toolchain_update_review_difftool.py` (launches `meld`/`tkdiff`/etc. per
code example if a GUI toolkit isn't wanted), and `toolchain_update_review.py`
(plain terminal text, the last resort). This is the one point in the whole
process that always needs you — see README.md's "Where you come in."

Four decisions are possible: `ignored_diff` (benign, the code example passes),
`fixed` (offered only when a fix was recorded for the code example: accept the
change to its code, no pin), `failed` (a real regression; the code example gets
pinned, with the button cost described above, and a recorded fix is
reverted first), and `needs_investigation` (park it; the code example stays
pending and comes back in the review tools, with the note that was left,
until it gets one of the others). A recorded `ignored_diff`, `fixed` or
`failed` is final as far as the tools are concerned; changing one means
editing `examples.yaml` by hand.

Each code example's record also says which toolchain versions each side
actually ran under (a block that already carried a pin ran under that pin
on the REF side and under DUT on the DUT side, and that matters
when reading a prove-stage difference), which stages differ
(`failed_stages`), and the block's `:class:`
values (`classes`), so a reviewer can tell an `ada-expect-compile-error`
block, which is supposed to fail to build, from one that is not.

The log files determine what the comparison script saves for each stage:

| Log files | Saved result |
| --- | --- |
| The REF and DUT logs match. | `diffs.<stage>.status` is `pass`. |
| The logs differ, or a log exists in only one run. | `diffs.<stage>.status` is `differs`. |
| Neither run has a log for the stage. | The stage is left out of `diffs`. |

For example, if a build failed under REF but succeeds under DUT, its
logs differ, so the stage is marked `differs`.

Nothing here is looked up from a stored list of "known" differences —
recognizing a printed pointer address or a random number is a judgment an
AI session can make fresh, correctly, every time it comes up, which is
also why there's no persisted registry of ignorable patterns to maintain
(and nothing that can drift out of sync with content that moves or
changes, the way such a registry did when this was tried).

## Checking for a newer version

Before updating, it's worth seeing what's actually available:
`toolchain_update_check_versions.py` queries the releases of
`alire-project/GNAT-FSF-builds` (<https://github.com/alire-project/GNAT-FSF-builds/releases>)
and proposes the latest stable release of each tool (`gnat`, `gnatprove`,
`gprbuild`), skipping drafts, pre-releases, `-rc`, `-snapshot`, and
anything not built for `x86_64-linux`.
[`vm_cache_gnat_fetch.sh`](../vm_cache_gnat_fetch.sh) is what downloads a
release, and [`vm_cache_gnat_install.sh`](../vm_cache_gnat_install.sh)
installs it on the VM.

## Switching the default

On the VM, "the default toolchain" is two things that have to agree: the
`[default_version]` lines in `toolchain.ini`, which the Python pipeline
reads, and the `/opt/ada/default/<tool>` symlinks, which the VM's `PATH`
goes through for every block without a pin. Provisioning creates the links
once; nothing re-points them afterwards on its own. Every step of this
process that changes the default (the provisional switch to DUT,
the restore, and the final bump) goes through
`toolchain_update_set_default.py`, which does both, and every test run
starts with `toolchain_update_preflight.py`, which refuses to run if the
compiler on `PATH` is not the one `toolchain.ini` names.

## Shrinking the toolchain list

Once an update has gone through, the toolchain list can be tidied up:
`toolchain_update_prune_ini.py` removes a version from `toolchain.ini`'s
`[toolchains]` once nothing pins it and it isn't the current default, and
`toolchain_update_vm_cleanup.sh` then removes the now-unlisted installs
from `/opt/ada` — after checking that none of them is still the target of a
`default` or `selected` link, in which case it removes nothing and says
why. Both only run after a successful, applied update.
