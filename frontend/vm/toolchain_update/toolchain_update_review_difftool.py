#! /usr/bin/env python3

"""Terminal tool that launches an external diff viewer per example.

Secondary fallback for reviewing escalated examples -- for whoever already
has, and prefers, an external diff viewer (`meld`, `tkdiff`, or anything
else that takes two file paths) over `toolchain_update_review_gui.py` (the
primary tool) or the plain-text `toolchain_update_review.py`. This is
closest to the original manual process this whole folder replaces: for each
example, it launches `--diff-tool` once per failed stage with the REF and
DUT logs, waits for it to close, then asks for a decision on the
terminal -- the same decision menu and record-keeping as the other two
tools, just with a real diff viewer doing the actual comparing.

Run on your own machine, not the VM: an external diff viewer needs a
display, which a plain SSH session into the epub VM doesn't have, and log
paths in `examples.yaml` are recorded as seen from the VM, needing the same
path translation the GUI uses (see `_common.vm_path_to_host`).

If the chosen `--diff-tool` isn't on PATH, or a stage is missing a log on
either side, this falls back to printing the recorded text and residual
diff instead of failing outright.
"""

from __future__ import annotations

import argparse
import os
import shutil
import subprocess
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from _common import (  # noqa: E402
    atomic_write_yaml, change_summary, example_label, fix_summary, load_yaml, pending_examples,
    prior_investigation_note, prompt_decision, read_full_log, record_review_decision, repo_root,
    toolchain_summary, vm_path_to_host,
)


def print_header(e: dict) -> None:
    print("\n" + "=" * 72)
    print(f"Project: {example_label(e)}")
    print(f"Toolchains: {toolchain_summary(e)}")
    if change_summary(e):
        print(change_summary(e))
    if e.get("expect_variable_output"):
        print("Note: this block carries ada-run-expect-variable-output (run output expected to vary)")
    prior = prior_investigation_note(e)
    if prior:
        print(prior)
    jr = e.get("judgment", {})
    if jr.get("ai_verdict"):
        print(f"AI first pass: {jr['ai_verdict']} (confidence {jr.get('ai_confidence')})")
        print(f"AI reasoning: {jr.get('ai_reasoning')}")
    fix = fix_summary(e)
    if fix:
        print("\n" + fix)
    print("\nInstructions:")
    print(jr.get("human_review", {}).get("instructions", ""))


def launch_diff(diff_tool: str, ref_path: str, dut_path: str) -> bool:
    """Launch the external diff tool, blocking until it's closed.

    Returns False (rather than raising) when the tool itself can't be
    started, so the caller can fall back to printing text instead of
    aborting the whole review session over one missing tool.
    """
    try:
        subprocess.run([diff_tool, ref_path, dut_path], check=False)
        return True
    except FileNotFoundError:
        print(f"error: diff tool '{diff_tool}' not found on PATH.")
        return False


def show_stage_diffs(e: dict, diff_tool: str, root: str) -> None:
    any_failed_stage = False
    for stage, result in e.get("diffs", {}).items():
        if result.get("status") != "differs":
            continue
        any_failed_stage = True

        ref_path = vm_path_to_host(result.get("ref_log"), root)
        dut_path = vm_path_to_host(result.get("dut_log"), root)
        if ref_path and dut_path and os.path.isfile(ref_path) and os.path.isfile(dut_path):
            # Flushed explicitly: the viewer writes to the same terminal, and
            # a block-buffered stdout (a pipe) would otherwise show its output
            # before this line.
            print(f"\nOpening {diff_tool} for stage '{stage}' "
                  f"({ref_path} vs {dut_path}) ...", flush=True)
            if launch_diff(diff_tool, ref_path, dut_path):
                continue

        # No usable pair of log files, or the diff tool itself couldn't run
        # -- fall back to whatever text is already on record, rather than
        # leaving the reviewer with nothing to go on for this stage.
        print(f"\n--- {stage}: showing recorded text instead of launching {diff_tool} ---")
        print(f"REF:\n{read_full_log(ref_path)}")
        print(f"DUT:\n{read_full_log(dut_path)}")
        if result.get("residual_diff"):
            print(f"\n--- {stage} residual diff ---")
            print(result["residual_diff"])

    if not any_failed_stage:
        print("(no failed stage recorded for this example -- nothing to diff)")


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--examples", required=True, help="examples.yaml to review")
    parser.add_argument("--diff-tool", default="meld",
                         help="External diff viewer to launch per example "
                              "(e.g. meld, tkdiff, vimdiff -- default: meld)")
    parser.add_argument("--reviewer", default=os.environ.get("USER", "unknown"),
                         help="Name recorded as the reviewer")
    parser.add_argument("--repo-root", default=repo_root(__file__),
                         help="Repo root on this machine, for translating VM log "
                              "paths back to host paths")
    parser.add_argument("--non-interactive", action="store_true",
                         help="List pending examples and exit, without prompting "
                              "(useful for a dry run or for scripting)")
    args = parser.parse_args()

    if not shutil.which(args.diff_tool):
        print(f"warning: '{args.diff_tool}' not found on PATH -- diffs will fall back "
              f"to printed text until it's installed, or a different --diff-tool is given.")

    data = load_yaml(args.examples, default={"examples": []})
    examples = data["examples"]
    pending = pending_examples(examples)

    if not pending:
        print("No examples pending human review.")
        return 0

    print(f"{len(pending)} example(s) pending review.")
    if args.non_interactive:
        for e in pending:
            print(f"  {example_label(e)}")
        return 0

    for e in pending:
        print_header(e)
        show_stage_diffs(e, args.diff_tool, args.repo_root)
        result = prompt_decision(e)
        if result is None:
            break
        decision, note = result
        if decision == "skip":
            continue

        record_review_decision(e, args.reviewer, decision, note)
        atomic_write_yaml(args.examples, {"examples": examples})
        print("Recorded.")

    remaining = len(pending_examples(examples))
    print(f"\n{remaining} example(s) still pending review.")
    return 1 if remaining else 0


if __name__ == "__main__":
    raise SystemExit(main())
