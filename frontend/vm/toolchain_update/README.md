# GNAT toolchain update

This folder contains a collection of tools that allow for assessing whether
the GNAT toolchain can be updated: they build, prove, and run every
published code example under the current default toolchain (REF) and a
candidate toolchain (DUT), then compare the output between the two.

## Prerequisites

Most of this runs on the epub VM, which already has everything it needs.
The one exception is the review tool (step 5 below), which runs on your own
machine and needs its own GUI toolkit installed once. Recent Debian/Ubuntu
Python refuses a bare `pip install` system-wide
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

[RUNBOOK.md](RUNBOOK.md) has the exact commands, in order, written precisely
enough that an AI assistant can follow it without having to interpret
anything — that's the intended way to run an update: hand it RUNBOOK.md and
let it work through the steps. Nothing stops you from running the same
commands by hand instead, but that's a fallback, not what it was written
for.

At a high level, running it (RUNBOOK.md's steps 0–12) means, in order:

1. **AI proposes, you confirm:** AI lists the available GNAT/GNATprove/
   GPRbuild versions (RUNBOOK.md's step 0 points to where) and proposes one
   — the latest stable release, by default. Confirm it, or ask for a
   different one if you have a specific version in mind.
2. **AI runs it:** build, prove, and run everything under today's default
   toolchain (REF). Before the run, a preflight check confirms that the
   compiler the VM will actually use is the one `toolchain.ini` names.
3. **AI runs it:** do the same again under the candidate (DUT), after
   switching both `toolchain.ini` and the VM's default toolchain links to
   it.
4. **AI runs it:** compare the two, example by example (RUNBOOK.md's
   **Compare** step).
5. **You decide:** every example whose output differs at all goes to you,
   regardless of how obvious the difference looks. AI writes a first-pass
   verdict and its reasoning next to each one, so most decisions are a
   glance at that and a click, but the decision is recorded by you, in a
   review tool. Where the difference is a real regression, AI first tries
   to fix the example's code so it works with the candidate (a newer
   compiler is often stricter about Ada 2022 syntax, for instance), checks
   the fix with the pipeline's own checker, and shows you the diff; you
   accept it or send the example to be pinned instead — a small window showing the REF and DUT output side by
   side for that one example, with the lines that actually differ
   highlighted (the same idea as tkdiff or meld). If nothing differs at
   all, there's nothing to review and this step is empty; that's the
   expected outcome when the candidate changes nothing, not a sign
   something broke. See below for more on this step.
6. **AI performs the update, or skips it:** if too many examples failed,
   AI skips the update entirely — no files change, nothing to review. If
   not, AI performs the actual GNAT toolchain update: writing the pins the
   comparison decided were needed, dropping ones no longer needed, and
   setting the new default version. A newly pinned example loses its
   button (the checker only allows a pin on a `no_button` block) but keeps
   being tested, through the class that stands in for the button; the
   final report lists every example that stopped being interactive. An
   example whose pin is no longer needed gets its button back the same
   way, from that class, and is listed too.
7. **AI asks, then cleans up:** if the update succeeded, a script removes
   the GNAT toolchain versions nothing needs anymore from the VM — but only
   after presenting you the final report and asking whether you're ready.
   See below.

## Where you come in

There are two real stops above, and they're not the same weight:

- **Step 5 always waits for you** when there is anything to decide. Every
  example sent there needs an actual decision, there's no way around it
  (see [PROCESS.md](PROCESS.md)'s "Judgment calls" for why). AI's verdict
  is advice next to each example, not a decision; the apply step refuses
  to run while anything is still undecided or parked as "needs
  investigation".
- **Step 7 is the one place in the whole process worth stopping to ask.**
  Steps 1 and 5 are the only other points needing you, and both are about
  giving AI information it needs to continue, not approving an action.
  Step 7 is different: it's about to delete installed toolchains from the
  VM, which is the one genuinely destructive, hard-to-reverse thing this
  process does. AI presents the final report (whether the update succeeded,
  the pass/fail counts, what got pinned or unpinned, which examples lost
  their button, which toolchain versions are about to go) and waits for
  you to say go ahead.

Step 6 isn't a checkpoint, on reflection: by the time AI reaches it, the
threshold has been (re-)computed against what step 5 actually decided, and
the per-example pin decisions were already made there too — there's
nothing left open to approve. Steps 2, 3, 4, and 6 are plain execution with
no judgment involved.

## More detail

[PROCESS.md](PROCESS.md) explains exactly what counts as a pass or a
failure, the threshold that decides whether an update goes through at all,
what a pin costs, and how the toolchain list gets tidied up afterward.
