#! /usr/bin/env python3

"""Review unresolved code examples in the terminal.

Show the comparison and any first-pass verdict. Save each human decision
in ``examples.yaml`` so review can resume later.
"""

from __future__ import annotations

import argparse
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from _common import (  # noqa: E402
    atomic_write_yaml, change_summary, example_label, fix_summary, load_yaml, pending_examples,
    prior_investigation_note, prompt_decision, record_review_decision, toolchain_summary,
)


def print_example(e: dict) -> None:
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
    jr = e["judgment"]
    if jr.get("ai_verdict"):
        print(f"AI first pass: {jr['ai_verdict']} (confidence {jr.get('ai_confidence')})")
        print(f"AI reasoning: {jr.get('ai_reasoning')}")
    fix = fix_summary(e)
    if fix:
        print("\n" + fix)
    print("\nInstructions:")
    print(jr["human_review"]["instructions"])
    for stage, result in e.get("diffs", {}).items():
        if result.get("status") == "differs" and result.get("residual_diff"):
            print(f"\n--- {stage} residual diff ---")
            print(result["residual_diff"])


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--examples", required=True, help="examples.yaml to review")
    parser.add_argument("--reviewer", default=os.environ.get("USER", "unknown"),
                         help="Name recorded as the reviewer")
    parser.add_argument("--non-interactive", action="store_true",
                         help="List pending examples and exit, without prompting "
                              "(useful for a dry run or for scripting)")
    args = parser.parse_args()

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
        print_example(e)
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
