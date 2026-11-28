# The policy, in detail

This file explains exactly what the comparison decides and why a given
code example ends up where it does. For how to actually run an update, see
[README.md](README.md); for the exact commands, see
[RUNBOOK.md](RUNBOOK.md).

## What happens to each code example

We compare the current toolchain with a proposed replacement to find out
what would change. REF is the current setup, including any version pins.
DUT is the set of toolchain versions selected for this update. A REF run
tests the current setup; a DUT run tests the selected versions.

Once REF and DUT have both run, every code example's output lands in one of two
buckets:

- **It matches exactly.** Nothing more to do — the code example passes.
- **It differs at all.** The comparison step never auto-explains a
  difference on its own — even an obviously benign one, like a printed
  pointer address or a random number. Every difference is escalated and
  gets an actual verdict (see "Judgment calls" below): if that verdict is
  that the difference is expected and benign, the code example still ends up
  passing, recorded as `ignored_diff`; otherwise it's a real failure, and
  one of two things happens to the code example: it is **fixed**, or it is
  **pinned**. A fix comes first: a newer compiler often rejects something an
  older one accepted (Ada 2022 syntax it only now checks properly, a formal
  package actual that needs named notation, a literal function that has to
  be a primitive), and the right answer to that is a small change to the
  code example's code, not freezing it on an old compiler. The AI session
  attempts such a fix, checks the changed block under DUT with
  the pipeline's own checker, and records it for the reviewer with a diff
  (see "Fixing instead of pinning" below). Only when no simple fix exists
  does the code example get (or keep) a `gnat=`/`gnatprove=`/`gprbuild=` pin to
  whichever version is already known to produce correct output for it.

A block that already carried a pin runs under that pin on the REF side and
under DUT on the DUT side (step 2 removes every pin for the DUT
run). If the two agree, or differ only benignly (`ignored_diff`), or the
code example is fixed, the pin has served its purpose and is dropped at apply
time; only a pin whose code example still fails under DUT is kept
(`pin_retained`).

### Code examples that now work

The opposite movement exists too: a code example that failed under the old
toolchain and passes under DUT -- because it was broken as
published (the checker reports it, but a hidden chapter is not blocking),
or because it was pinned to an older version for a failure DUT
no longer has. The comparison tells these apart from regressions by the
checker's own verdict on each side (`change_kind: improvement`, derived
from `block_checks.json`, which already accounts for what a block expects:
an `ada-expect-compile-error` block whose build newly succeeds is a
*regression* of the code example's point, not an improvement). An improvement
is reviewed like any other difference, and the normal decision is
`ignored_diff`: the code example passes from now on, and a pin it carried is
dropped at apply time like any pin no longer needed. Only prose that
describes the old failure turns it into a content author's decision.

## Fixing instead of pinning

A fix is a change to the code example's code block only (the lines between the
`.. code::` directive and the next paragraph), made by the AI session
during RUNBOOK.md's step 8 through `toolchain_update_fix.py`: `snapshot`
records the block's current text, the block is edited, `check` runs the
pipeline's checker on that one block with DUT, and
`record` stores the fixed text, the diff and the check result in
`examples.yaml` and sets the first-pass verdict to `fixed`. A fix that does
not pass the check is not recorded; it is reverted and the code example falls
back to a pin.

A fix is only acceptable when the prose around the block stays correct
word for word. The prose is the course; the code block illustrates it, and
rewriting the illustration so that the text no longer matches it is not a
fix. So a code example is **pinned, not fixed**, whenever:

- its point is a diagnostic (a compile error, a flow or proof message, a
  runtime failure) that DUT no longer produces -- no code change
  brings back an error the compiler has stopped reporting, and the prose
  describing that error has to stay as it is until a content author
  rewrites the code example;
- the change would need the prose to be updated to stay true (it names a
  construct, a declaration place, or a message that the fix changes), or
  the prose quotes or paraphrases the old compiler message;
- the change would alter what the code example demonstrates: an annotation the
  prose does not explain, a workaround that is not the idiom being taught,
  or a restructuring that changes what the reader is shown. Moving a
  declaration without changing it (into a package, so that a function is a
  primitive) keeps the demonstration and is allowed; replacing the
  construct the prose talks about is not. The test is always the same:
  does the prose still describe the block as it now reads?

In every such case the pin keeps the code example exactly as published, under
the older toolchain, and the fix record's note (or the review note) says
what a content author would have to decide later. A fix that keeps the
prose true -- a named association where the Ada reference manual requires
one, a declaration moved so that it is a primitive, an initialization the
prover asks for and the text does not contradict -- is what this path is
for.

The check is against DUT only: if the update goes through, DUT is the
default the fixed code example runs under; if it is aborted, every fix is
reverted with everything else (RUNBOOK.md step 9), so nothing
the old default never saw survives. A code example that was pinned before and
is fixed now loses its pin at apply time like any pin no longer needed.

The reviewer sees the fix next to the REF/DUT output and decides `fixed`
(accept it; no pin) or anything else, in which case the apply step reverts
the change before doing whatever that other decision means -- the
reviewer's decision is what ends up in `content/`, never the attempt.

Each code example's record also says which toolchain versions each side
actually ran under (a block that already carried a pin ran under that pin
on the REF side and under DUT on the DUT side, and that matters
when reading a prove-stage difference), which stages differ
(`failed_stages`; per stage, `diffs.<stage>.status` is `pass`, `differs`
or `absent` -- "differs", because a build that used to fail and now
compiles differs just as much as the reverse), and the block's `:class:`
values (`classes`), so a reviewer can tell an `ada-expect-compile-error`
block, which is supposed to fail to build, from one that is not.

## What a pin costs

The checker only accepts a toolchain pin on a `no_button` block. Pinning a
code example that has a `run_button`, `compile_button`, or `prove_button`
therefore means replacing that button with `no_button`. A `no_button` block
asks the checker for nothing on its own, so the apply step also adds the
class the pipeline treats as that button's equivalent (`ada-run` for
`run_button`, `ada-compile` for `compile_button`, `ada-prove`,
`ada-prove-flow`, `ada-prove-flow-report-all` or `ada-prove-report-all` for
the prove buttons) -- the same way every pinned block already in `content/`
is written. The code example keeps building, running and proving in the test
suite, but stops being interactive on the published page. A new pin names
every tool whose version differed between the two runs, to the versions
the REF side actually ran under: a regression seen at the build or prove
stage cannot be attributed to one tool from the outside, so all three are
frozen together, which also keeps that gprbuild version installed. That is a
reader-visible regression, which is why the apply step records every such
block under `applied.interactivity_lost` in `report.yaml` (flagging the
ones in hidden content) and prints the list at the end, and why the final
report in RUNBOOK.md's step 12 has to include it.

The reverse happens when a pin is dropped. The website's backend runs only
the default toolchain, so a pinned block carries `no_button` for one reason
alone: its toolchain cannot be offered to the reader. Once the pin goes,
the apply step turns the block's equivalent classes back into the buttons
they stand for (`ada-run` becomes `run_button`, `ada-compile`
`compile_button`, the prove classes their prove buttons) and removes those
classes, so a pin and its removal round-trip a block exactly; every such
block is listed under `applied.interactivity_restored` and in the step 12
report.

## The variable-output class

`toolchain_update_lint_variable_output.py` flags blocks that likely need
the `ada-run-expect-variable-output` class — a durable, content-visible
note from the author that *this* code example's run output is known to vary
(a printed address, a random number, a clock read). The pipeline itself
does not interpret the class. Within this process, the comparison records
it per code example (`expect_variable_output`) and the review tools show it, so
whoever decides a run-stage difference knows it was expected all along.
The class never says *what* varies in a specific comparison; that judgment
is made fresh every time a difference actually shows up, not looked up from
anything stored.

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
