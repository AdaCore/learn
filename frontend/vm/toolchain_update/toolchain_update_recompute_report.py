#! /usr/bin/env python3

"""Refresh the update decision from the saved example statuses.

Recalculate the failure rate and compare it with the configured limit.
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
        print(f"{remaining} example(s) still pending review.")

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
