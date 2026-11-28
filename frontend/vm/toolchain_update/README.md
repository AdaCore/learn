# GNAT toolchain update

This folder contains a collection of tools that allow for assessing
whether the GNAT toolchain can be updated: they build, prove, and run
every published code example under the current configuration (REF) and
the toolchain versions selected for testing (DUT), then compare the
output between the two.

## Update overview

This overview shows the order of the update and who acts in each phase.
Follow a phase's link for its goal and detailed explanation.

| Phase | Who does what |
| --- | --- |
| [Choose DUT versions](#choose-dut-versions) | **AI proposes, you confirm.** |
| [Test the reference toolchain](#test-the-reference-toolchain) | **AI runs it.** |
| [Test DUT](#test-dut) | **AI runs it**, then restores the starting setup. |
| [Compare the results](#compare-the-results) | **AI runs it.** |
| [Review differences and try fixes](#review-differences-and-try-fixes) | **AI proposes verdicts and checked fixes, you decide** every difference. |
| [Apply or skip the update](#apply-or-skip-the-update) | **AI performs the update, or skips it**, based on the reviewed results and failure threshold. |
| [Remove unused toolchains](#remove-unused-toolchains) | **AI asks, you approve, then AI cleans up.** |

## Prerequisites

Testing and reviewing use separate environments: the epub VM already has
the tools for checking code examples, while the
[review GUI](#decide-how-to-handle-differences) runs on your own
machine. Its GUI toolkit needs to be installed once. Recent
Debian/Ubuntu Python refuses a bare `pip install` system-wide
("externally-managed-environment"), so this needs a virtual environment:

```
python3 -m venv frontend/vm/toolchain_update/.venv

frontend/vm/toolchain_update/.venv/bin/pip install \
  -r frontend/vm/toolchain_update/requirements-gui.txt
```

Run the GUI through that same venv's Python from then on, e.g.:

```
frontend/vm/toolchain_update/.venv/bin/python3 \
  frontend/vm/toolchain_update/toolchain_update_review_gui.py --examples <run-dir>/examples.yaml
```

Run the shell scripts in this folder with `bash <script>` so they do not
depend on executable permissions.

## How to run an update

The update compares REF and DUT before applying reviewed changes and
removing unused versions.

[RUNBOOK.md](RUNBOOK.md) provides the exact commands in order. The
intended workflow is to give it to an AI assistant, which runs the
commands and pauses for your decisions. You can also follow the same
commands by hand. The following phases summarize the runbook's steps
0–12.

### Choose DUT versions

**Goal**: Agree on the GNAT, GNATprove, and GPRbuild versions to assess
before starting the tests.

The AI lists the available GNAT, GNATprove, and GPRbuild versions and
proposes the latest stable release of each by default. You confirm those
versions or choose others before testing begins. See
[runbook step 0](RUNBOOK.md#0-set-up).

### Test the reference toolchain

**Goal**: Capture the behavior of the published code examples before the
update, including any failures that already exist.

The AI builds, proves, and runs the code examples under the reference
toolchain (REF), respecting existing version pins. A pin requires a code
example to use a particular tool version instead of the default. Before
the run, a preflight check confirms that the compiler the VM will use is
the one `toolchain.ini` names. See
[runbook step 1](RUNBOOK.md#1-run-ref).

### Test DUT

**Goal**: Find out whether the proposed toolchain can build, prove, and
run the same code examples with their expected results.

The AI temporarily removes the pins, switches both `toolchain.ini` and
the VM's default toolchain links to DUT, and repeats the tests.
Afterward, it restores the starting content, configuration, and
toolchain links before reviewing the results. See
[runbook steps 2–5](RUNBOOK.md#2-unpin-every-code-example).

### Compare the results

**Goal**: Find every output difference that needs a decision before the
update can proceed.

The AI compares the REF and DUT output for each code example and
collects every difference for review. It also checks the recorded
checker results and source coverage: matching logs can include matching
failures, and both runs can omit the same code examples. See
[runbook step 7](RUNBOOK.md#7-compare).

### Review differences and try fixes

**Goal**: Decide whether each difference is acceptable, can be fixed
without changing what the code example teaches, or requires a pin to an
older toolchain.

The AI supplies a proposed verdict and explanation for every difference.
For a regression, it first tries a small code-only fix and checks it
under DUT with the pipeline's own checker. A fix must keep what the code
example teaches unchanged and leave the surrounding prose correct;
otherwise the code example needs a pin. See
[Fixing instead of pinning](PROCESS.md#fixing-instead-of-pinning).

You
[decide how to handle each difference](#decide-how-to-handle-differences),
including whether to accept a proposed fix. If no outputs differ, no
code examples need this review. See
[runbook step 8](RUNBOOK.md#8-render-a-first-pass-verdict-then-review).

### Apply or skip the update

**Goal**: Apply the reviewed update if the remaining failure rate is
within the allowed threshold; otherwise restore the starting setup.

The AI recomputes the failure rate after review and checks it against
the [threshold](PROCESS.md#threshold). If too many published code
examples still fail, it aborts the update, reverts attempted fixes, and
verifies that the starting content, configuration, and toolchain links
are restored.

Otherwise, it applies the accepted fixes and required pins, drops
obsolete pins, and sets the new defaults. It then validates the changed
content and removes unused versions from the configuration. See
[runbook steps 9–11](RUNBOOK.md#9-recompute-the-decision-then-check-it).

Pinning an interactive code example removes its website button while
retaining the equivalent automated checks. Dropping an obsolete pin
restores the corresponding buttons. The final report lists both kinds of
change; see [What a pin costs](PROCESS.md#what-a-pin-costs).

### Remove unused toolchains

**Goal**: Delete toolchain installations that are no longer needed
without removing any version still required by a code example.

After a successful update and final validation, the AI runs the cleanup
script without deleting anything to identify unused installations. It
presents the final report and
[asks for your approval](#approve-toolchain-removal) before removing
them. See
[runbook step 12](RUNBOOK.md#12-present-the-report-then-clean-up-the-vm).

## Where you come in

Your decisions determine which versions are tested, how differences are
handled, and whether unused installations may be deleted. The AI waits
for your input at the following points.

### Confirm DUT versions

**Goal**: Make sure the comparison tests the versions you want to adopt.

Review the AI's proposal for GNAT, GNATprove, and GPRbuild. Confirm
those versions or specify a different set; the AI waits for your choice
before starting the comparison.

### Decide how to handle differences

**Goal**: Ensure every output difference has your decision before any
proposed fix or pin is applied.

The GUI shows REF and DUT output side by side, highlights differing
lines, and presents the AI's reasoning and any checked fix. Use it to
keep a record of your decision for each code example:

- Accept a benign output difference.
- Accept a checked fix so the code example can use DUT.
- Treat the difference as a regression and require an older-toolchain
  pin.
- Mark the code example as "needs investigation" and leave its decision
  pending.

Every difference needs your decision, regardless of the AI's confidence.
The apply step refuses to run while any code example is undecided or
marked as "needs investigation". See
[Judgment calls](PROCESS.md#judgment-calls) for the review tools and
decision rules.

### Approve toolchain removal

**Goal**: Ensure you have reviewed the update's outcome and the exact
versions proposed for deletion before any installation is removed.

The AI presents the final report, covering:

- Whether the update succeeded and whether final validation passed.
- The pass/fail counts for published and hidden code examples.
- Which code examples were fixed, received a pin, kept one, or lost one.
- Which code examples lost their interactive buttons or regained them.
- The exact installed toolchain versions proposed for deletion.

The AI waits for your explicit approval before deleting those
installations. Applying the already reviewed changes needs no separate
approval: the code example decisions and recomputed threshold determine
whether the update proceeds.

## More detail

Use [PROCESS.md](PROCESS.md) to understand the rules behind the update.
It explains what counts as a pass or a failure, the threshold that
decides whether an update goes through, what a pin costs, and how unused
versions are removed afterward.
