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
