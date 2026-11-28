#! /usr/bin/env python3

"""Compare the REF and DUT logs for each code block.

Match blocks by source file and directive line. Omit blocks with no
build, run, or proof logs on either side. Record every log difference
for human review, including stages that ran on one side only.
Record the checker outcome separately from the log comparison.

Write the per-block evidence to ``examples.yaml`` and the initial
update decision to ``report.yaml``.
"""

from __future__ import annotations

import argparse
import difflib
import fnmatch
import glob
import json
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from _common import (  # noqa: E402
    TOOLS, VARIABLE_OUTPUT_CLASS, atomic_write_yaml, find_directive_index, load_yaml,
    counts_line, normalize_path, summarize_examples, utc_now_iso,
)

from rst_code_example_pipeline import blocks as rst_blocks  # noqa: E402
from rst_code_example_pipeline import constants as rst_constants  # noqa: E402

LOG_NAMES = ("build.log", "run.log", "prove.log")
FLUSH_EVERY = 50


def block_key(rst_file: str, line_start: int) -> str:
    """Identify one checked block by its source location."""
    return f"{rst_file}:{line_start}"


def load_hidden_markers(content_dir: str) -> tuple[list[str], list[str]]:
    """Read the course names and file patterns that mark hidden content."""
    def read_lines(path: str) -> list[str]:
        if not os.path.isfile(path):
            return []
        with open(path, "r", encoding="utf-8") as f:
            return [line.strip() for line in f if line.strip()]

    hidden_courses = read_lines(os.path.join(content_dir, "hidden.txt"))
    hidden_contents = read_lines(os.path.join(content_dir, "hidden_contents.txt"))
    return hidden_courses, hidden_contents


def is_hidden_rst_file(rst_file: str, content_dir: str,
                       hidden_courses: list[str], hidden_contents: list[str]) -> bool:
    rel = os.path.relpath(rst_file, content_dir)
    rel_parts = rel.split(os.sep)
    for course in hidden_courses:
        course_parts = course.split("/")
        if rel_parts[:len(course_parts)] == course_parts:
            return True
    for pattern in hidden_contents:
        if fnmatch.fnmatch(rel, pattern):
            return True
    return False


def directive_line(rst_file: str, line_start: int, file_cache: dict[str, list[str]]) -> int:
    """Return the 1-based directive line for a checked block.

    Use the same directive lookup as the unpin manifest so the two records
    can be matched by file and line.
    """
    if rst_file not in file_cache:
        with open(rst_file, "r", encoding="utf-8") as f:
            file_cache[rst_file] = f.readlines()
    return find_directive_index(file_cache[rst_file], line_start) + 1


def find_checked_blocks(run_root: str) -> dict[str, dict]:
    """Read block metadata and index the blocks by source location."""
    mapping: dict[str, dict] = {}
    file_cache: dict[str, list[str]] = {}
    for log_name in LOG_NAMES:
        for log_path in glob.glob(os.path.join(run_root, "**", log_name), recursive=True):
            block_dir = os.path.abspath(os.path.dirname(log_path))
            info_path = os.path.join(block_dir, rst_constants.BLOCK_INFO_FILENAME)
            block = rst_blocks.CodeBlock.from_json_file(info_path)
            if block is None:
                print(f"warning: {block_dir} has no readable "
                      f"{rst_constants.BLOCK_INFO_FILENAME} -- skipping it, "
                      f"it can't be matched to a source location.")
                continue
            # Normalize paths so comparison and unpin records can match.
            rst_file = normalize_path(block.rst_file)
            key = block_key(rst_file, block.line_start)
            if key in mapping:
                continue  # same block, found via a second log name
            try:
                line = directive_line(rst_file, block.line_start, file_cache)
            except (FileNotFoundError, ValueError) as e:
                print(f"warning: couldn't resolve the directive line for "
                      f"{rst_file}:{block.line_start} ({e}). Using line_start, which "
                      f"may not match the directive line in the unpin manifest.")
                line = block.line_start
            mapping[key] = {
                # The record's own key uses the directive line, so it reads
                # the same as `line`; the mapping's key above keeps the raw
                # line_start only because that is what both sides' block_info
                # agree on before any file is read.
                "key": block_key(rst_file, line),
                "dir": block_dir,
                "project": block.project,
                "rst_file": rst_file,
                "line": line,
                "toolchain": {
                    tool: list(getattr(block, f"{tool}_version")) for tool in TOOLS
                },
                "classes": list(block.classes or []),
            # The checker outcome already accounts for expected failures.
                "check_ok": _check_status(block_dir),
            }
    return mapping


def _check_status(block_dir: str) -> bool | None:
    path = os.path.join(block_dir, rst_constants.BLOCK_CHECKS_FILENAME)
    if not os.path.isfile(path):
        return None
    try:
        with open(path, "r", encoding="utf-8") as f:
            return bool(json.load(f).get("status_ok"))
    except (OSError, ValueError):
        return None


def change_kind(ref_ok: bool | None, dut_ok: bool | None) -> str:
    """Classify the change in checker outcomes between REF and DUT.

    Return ``unknown`` if either side lacks a checker outcome.
    """
    if ref_ok is None or dut_ok is None:
        return "unknown"
    if ref_ok and not dut_ok:
        return "regression"
    if not ref_ok and dut_ok:
        return "improvement"
    return "output_differs" if ref_ok else "still_failing"


def read_log(project_dir: str, log_name: str) -> list[str] | None:
    path = os.path.join(project_dir, log_name)
    if not os.path.isfile(path):
        return None
    with open(path, "r", encoding="utf-8", errors="replace") as f:
        return f.readlines()


def diff_stage(ref_lines: list[str] | None, dut_lines: list[str] | None,
               ref_log_path: str | None, dut_log_path: str | None) -> dict:
    if ref_lines is None and dut_lines is None:
        return {"status": "absent"}
    if ref_lines is None or dut_lines is None:
        # Only the side that has a log gets a path; a path for a stage that
        # never ran would point at a file that does not exist.
        return {"status": "differs", "reason": "present in only one of REF/DUT",
                "ref_log": ref_log_path if ref_lines is not None else None,
                "dut_log": dut_log_path if dut_lines is not None else None}

    if ref_lines == dut_lines:
        return {"status": "pass"}

    diff_text = "".join(difflib.unified_diff(
        ref_lines, dut_lines, fromfile="ref", tofile="dut", n=1,
    ))
    return {
        "status": "differs",
        "residual_diff": diff_text[:4000],  # bounded, so one huge log can't blow up the YAML
        # Full paths, not just the truncated diff above -- a review tool
        # needs the complete REF/DUT output to show a real side-by-side,
        # not only the unified-diff excerpt.
        "ref_log": ref_log_path,
        "dut_log": dut_log_path,
    }


def compare_block(key: str, info: dict, ref_info: dict | None, dut_info: dict | None,
                  hidden: bool) -> dict:
    project, rst_file, line = info["project"], info["rst_file"], info["line"]
    ref_dir = ref_info["dir"] if ref_info else None
    dut_dir = dut_info["dir"] if dut_info else None

    stages = {}
    failed_stages: list[str] = []
    for log_name in LOG_NAMES:
        stage = log_name.rsplit(".", 1)[0]
        ref_log_path = os.path.join(ref_dir, log_name) if ref_dir else None
        dut_log_path = os.path.join(dut_dir, log_name) if dut_dir else None
        ref_lines = read_log(ref_dir, log_name) if ref_dir else None
        dut_lines = read_log(dut_dir, log_name) if dut_dir else None
        if ref_lines is None and dut_lines is None:
            continue
        result = diff_stage(ref_lines, dut_lines, ref_log_path, dut_log_path)
        stages[stage] = result
        if result["status"] == "differs":
            failed_stages.append(stage)

    classes = set((ref_info or {}).get("classes", [])) | set((dut_info or {}).get("classes", []))
    expect_variable = VARIABLE_OUTPUT_CLASS in classes
    first_failed_stage = failed_stages[0] if failed_stages else None

    status = "failed" if failed_stages else "pass"
    ref_ok = ref_info.get("check_ok") if ref_info else None
    dut_ok = dut_info.get("check_ok") if dut_info else None
    kind = change_kind(ref_ok, dut_ok) if failed_stages else None
    record = {
        "key": info["key"], "project": project, "rst_file": rst_file, "line": line,
        "status": status, "hidden": hidden,
        "failed_stages": failed_stages,
        "change_kind": kind,
        "ref_check_ok": ref_ok,
        "dut_check_ok": dut_ok,
        "classes": sorted(classes),
        "ref_toolchain": ref_info["toolchain"] if ref_info else None,
        "dut_toolchain": dut_info["toolchain"] if dut_info else None,
        "expect_variable_output": expect_variable,
        "diffs": stages,
    }

    if status == "failed":
        variable_hint = (
            " The author marked this block as having variable runtime output."
            if expect_variable else "")
        kind_hint = {
            "regression": " The checker passed under REF and failed under DUT.",
            "improvement": " The checker failed under REF and passed under DUT.",
            "still_failing": " The checker fails this block on both sides; only the output of "
                             "the failure differs.",
            "output_differs": "",
            "unknown": " (No checker record on one side; the kind of change is unknown.)",
        }[kind]
        record["disposition"] = "escalated_to_human"
        record["judgment"] = {
            "ai_verdict": None,
            "ai_confidence": None,
            "ai_reasoning": None,
            "human_review": {
                "instructions": (
                    f"Output differs for {project} ({rst_file}:{line}). "
                    f"First differing stage: {first_failed_stage}."
                    + kind_hint + variable_hint
                ),
                "reviewer": None,
                "decision": None,
                "note": None,
                "timestamp": None,
            },
        }

    return record


def load_run_info(output_dir: str, explicit: str | None) -> dict | None:
    """Read the available run metadata, excluding the full preflight details."""
    path = explicit or (os.path.abspath(output_dir).rstrip(os.sep) + ".run.yaml")
    info = load_yaml(path, default=None)
    if info is None:
        print(f"warning: {path} not found -- this output tree wasn't produced by "
              f"toolchain_update_run.sh, so the report can't say what toolchain or "
              f"make status it came from.")
        return None
    info = dict(info)
    info.pop("toolchain_detail", None)  # the preflight dump; too verbose for the report
    return info


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--ref-dir", required=True, help="REF run's test_output directory")
    parser.add_argument("--dut-dir", required=True, help="DUT run's test_output directory")
    parser.add_argument("--ref-run-info", help="ref.run.yaml (default: <ref-dir>.run.yaml)")
    parser.add_argument("--dut-run-info", help="dut.run.yaml (default: <dut-dir>.run.yaml)")
    parser.add_argument("--report", required=True, help="report.yaml to write")
    parser.add_argument("--examples", required=True, help="examples.yaml to write")
    parser.add_argument("--content-dir", default="content",
                        help="Used only to classify examples as published vs. hidden")
    parser.add_argument("--threshold-percent", type=float, default=10.0)
    args = parser.parse_args()

    content_dir = normalize_path(args.content_dir)

    ref_run = load_run_info(args.ref_dir, args.ref_run_info)
    dut_run = load_run_info(args.dut_dir, args.dut_run_info)

    ref_blocks = find_checked_blocks(os.path.abspath(args.ref_dir))
    dut_blocks = find_checked_blocks(os.path.abspath(args.dut_dir))
    all_keys = sorted(set(ref_blocks) | set(dut_blocks))
    only_ref = len(set(ref_blocks) - set(dut_blocks))
    only_dut = len(set(dut_blocks) - set(ref_blocks))
    if only_ref or only_dut:
        print(f"warning: {only_ref} block(s) appear only in REF and {only_dut} only in DUT. "
              f"Each counts as a failure below. If the numbers are large, one run was "
              f"probably truncated -- check the make logs and <kind>.run.yaml.")

    hidden_courses, hidden_contents = load_hidden_markers(content_dir)

    examples: list[dict] = []
    for i, key in enumerate(all_keys):
        info = ref_blocks.get(key) or dut_blocks.get(key)
        hidden = is_hidden_rst_file(info["rst_file"], content_dir,
                                    hidden_courses, hidden_contents)
        record = compare_block(key, info, ref_blocks.get(key), dut_blocks.get(key), hidden)
        examples.append(record)
        if (i + 1) % FLUSH_EVERY == 0 or i + 1 == len(all_keys):
            atomic_write_yaml(args.examples, {"examples": examples})
            print(f"compared {i + 1}/{len(all_keys)}")

    report = {
        "meta": {
            "created": utc_now_iso(),
            "ref_dir": args.ref_dir,
            "dut_dir": args.dut_dir,
            "ref_run": ref_run,
            "dut_run": dut_run,
            "blocks_only_in_ref": only_ref,
            "blocks_only_in_dut": only_dut,
            "threshold_percent": args.threshold_percent,
        },
        "summary": summarize_examples(examples, args.threshold_percent),
    }
    atomic_write_yaml(args.report, report)

    s = report["summary"]
    ps = s["published"]
    relation = ">" if s["decision"] == "abort" else "<="
    print(f"\npublished: {counts_line(ps)} ({ps['failed_percent']}% {relation} "
          f"{args.threshold_percent}% threshold -> decision: {s['decision']})")
    if s["hidden"]["total"]:
        print(f"hidden: {counts_line(s['hidden'])} (not counted toward the decision)")
    total_failed = ps["failed"] + s["hidden"]["failed"]
    if total_failed:
        kinds: dict[str, int] = {}
        for e in examples:
            if e.get("change_kind"):
                kinds[e["change_kind"]] = kinds.get(e["change_kind"], 0) + 1
        print("by kind of change: " + ", ".join(f"{k} {n}" for k, n in sorted(kinds.items())))
        print(f"{total_failed} example(s) need review.")

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
