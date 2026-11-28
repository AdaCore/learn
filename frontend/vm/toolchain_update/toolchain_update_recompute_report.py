#! /usr/bin/env python3

"""Recompute report.yaml's decision after review has resolved examples.

toolchain_update_compare.py's own summary is a snapshot from the moment it
ran: every example it couldn't resolve on its own starts out counted as
``failed`` toward the threshold, including ones a reviewer later marks
``ignored_diff``. Checking the decision without running this first means
checking a number that's frozen from before any of that review happened --
an update could show as ``abort`` at compare time and still genuinely
deserve ``proceed`` once the real (reviewed) failure rate is in, or the
other way around if a reviewer decides something is a real regression.

Run this once review has nothing left pending (or whenever you want an
up-to-date decision mid-review), then check report.yaml's decision again.
"""

from __future__ import annotations

import argparse
import sys
import os

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from _common import (  # noqa: E402
    atomic_write_yaml, counts_line, load_yaml, pending_examples, summarize_examples,
)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--report", required=True, help="report.yaml to update")
    parser.add_argument("--examples", required=True, help="examples.yaml to read")
    args = parser.parse_args()

    report = load_yaml(args.report, default={})
    examples = load_yaml(args.examples, default={"examples": []})["examples"]

    threshold_percent = report.get("meta", {}).get("threshold_percent", 10.0)
    report["summary"] = summarize_examples(examples, threshold_percent)
    atomic_write_yaml(args.report, report)

    s = report["summary"]
    relation = ">" if s["decision"] == "abort" else "<="
    print(f"published: {counts_line(s['published'])} "
          f"({s['published']['failed_percent']}% {relation} {threshold_percent}% threshold "
          f"-> decision: {s['decision']})")
    if s["hidden"]["total"]:
        print(f"hidden: {counts_line(s['hidden'])} (not counted toward the decision)")

    remaining = len(pending_examples(examples))
    if remaining:
        print(f"{remaining} example(s) still pending review -- this decision will "
              f"change further once they're resolved.")

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
