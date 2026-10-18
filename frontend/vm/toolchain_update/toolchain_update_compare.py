#! /usr/bin/env python3

"""Compare a REF run's output against a DUT run's, example by example.

Walks the two ``dist/test_output`` trees produced by
``toolchain_update_run.sh ref`` and ``... dut``. Each is diffed
``build.log``/``run.log``/``prove.log`` by line. A block whose directory
holds none of those logs (a syntax-only or unchecked block, for instance)
produced nothing to compare and is not an example here at all, so the
example count is lower than the number of extracted blocks.

The join key between REF and DUT is **not** the project name. A project
name can legitimately be shared by several ``.. code::`` blocks in the same
file -- a common pattern here is showing a declaration in one block and a
client using it in a later one, both under the same ``project=`` so they
build as one combined unit, but each gets checked (and can be pinned)
independently and lands in its own
``projects/<A>/<B>/<...>/<content-hash>/`` directory. Keying by project name
alone would silently collapse two unrelated check results into one, or
match the wrong one of several when adding a pin. The actual join key here
is each block's own ``(rst_file, line_start)``, read straight out of the
``block_info.json`` extraction already wrote next to its logs -- the same
authoritative record ``toolchain_update_apply.py`` can act on directly,
with no re-searching by name needed.

Each example also records which toolchain versions each side actually ran
under (``ref_toolchain``/``dut_toolchain``, from the same ``block_info.json``
-- a previously pinned block ran under its pin on the REF side and under
the candidate on the DUT side, and a reviewer needs to know that), and
whether the block carries the ``ada-run-expect-variable-output`` class
(``expect_variable_output``), which is the content author's note that a
run-stage difference was expected all along. Neither changes the status
here; both are shown to whoever decides.

Two outcomes per example at this step:

- **Bit-exact** across every log that exists for it -> ``status: pass``.
- **Anything else** -> ``status: failed``, escalated for a verdict (see the
  ``judgment`` schema below). Per stage, ``diffs.<stage>.status`` is
  ``pass``, ``differs`` or ``absent`` -- "differs" and not "failed", because
  a difference says nothing about which side succeeded: a build that used
  to fail and now compiles differs just as much as the reverse. The
  stages that differ are also listed flat under ``failed_stages``. A stage
  whose log exists on one side only (the other side never ran it, e.g. a
  run after a build that newly fails) is ``differs`` with a ``reason`` and
  only that side's log path, and no ``residual_diff``. The
  block's ``:class:`` values under ``classes`` (an
  ``ada-expect-compile-error`` block is *supposed* to fail to build), and
  every log path is absolute, as seen from the machine the comparison
  ran on, so the host-side review tools can translate it. ``change_kind``
  says how the checker's own verdict (``block_checks.json``, which already
  accounts for what the block expects) moved between the sides:
  ``regression``, ``improvement`` (failed under REF, passes under DUT --
  a previously broken or needlessly pinned example), ``output_differs``,
  ``still_failing`` or ``unknown``; see ``change_kind()``. This script does not itself render one --
  producing ``ai_verdict``/``ai_confidence``/``ai_reasoning`` is deliberately
  left to whatever is running this step (an AI session following
  RUNBOOK.md, which can recognize a known-benign shape -- a printed pointer
  address, a random number -- on sight, the same way every time, with no
  stored pattern needed), which can fill in a ``judgment`` block before or
  while running one of the review tools. What this script guarantees is
  that every difference is surfaced with its full evidence, never silently
  dropped or auto-explained away by a stored rule that could have gone
  stale (an earlier version of this script tried exactly that, matching
  against a hand-maintained registry file keyed by project/line -- dropped
  because the registry could drift out of sync with content that moved or
  changed, and because re-recognizing an obvious shape costs an AI session
  moments, not a meaningful markup of effort, so there was nothing the
  registry was actually saving by existing).

A human decision recorded later (via a review tool) can still set an
example's status to ``ignored_diff`` -- that status exists, it's just never
produced by this script itself. Run ``toolchain_update_recompute_report.py``
after review finishes, before checking ``report.yaml``'s decision: the
threshold check here only sees what was known at compare time, which
treats every review-pending example as ``failed`` -- the recompute step is
what lets a since-resolved ``ignored_diff`` actually count as one.

The ``<kind>.run.yaml`` files ``toolchain_update_run.sh`` writes next to
each output tree (make's exit status, start/finish, the toolchain the
preflight check found) are copied into ``report.yaml``'s ``meta`` so the
report says what was actually run, not just what was compared.

Writes ``report.yaml`` (summary + decision) and ``examples.yaml`` (per-example
detail). ``examples.yaml`` is rewritten via atomic replace every 50 examples
and at the end -- often enough that an interruption loses little, rarely
enough that ~2000 examples don't turn into a quadratic amount of YAML
dumping over a synced folder.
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
    """The stable identifier for one checked block: its own source location.

    Used as the key throughout -- in examples.yaml, and by
    toolchain_update_apply.py to act on the exact block a record describes,
    with no re-matching by project name required.
    """
    return f"{rst_file}:{line_start}"


def load_hidden_markers(content_dir: str) -> tuple[list[str], list[str]]:
    """Read hidden.txt (whole hidden courses) and hidden_contents.txt
    (individual hidden files/globs within otherwise-published courses).

    Mirrors the Makefile's own HIDDEN_BOOKS/HIDDEN_CONTENTS handling
    (frontend/Makefile's rst_hidden_files/filter_rst_files) closely enough
    to classify examples correctly, without reimplementing Make's exact
    shell-glob semantics line for line.
    """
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
    """The actual ``.. code::`` line number (1-based) for a block.

    ``block.line_start`` (from ``block_info.json``) is not that line itself
    -- see ``_common.find_directive_index``. Resolving it here, against the
    live file, is what makes this number match exactly what
    ``toolchain_update_unpin.py`` recorded in ``unpin_manifest.yaml`` for
    the same block (both scan backward from the same anchor against files
    whose *line numbers* are identical before and after unpinning, even
    though a pinned line's *text* differs) -- which is what lets
    ``toolchain_update_apply.py`` match the two by plain (file, line).
    """
    if rst_file not in file_cache:
        with open(rst_file, "r", encoding="utf-8") as f:
            file_cache[rst_file] = f.readlines()
    return find_directive_index(file_cache[rst_file], line_start) + 1


def find_checked_blocks(run_root: str) -> dict[str, dict]:
    """Map each checked block's key (see ``block_key``) to its info.

    A checked block's directory holds its own ``block_info.json`` (written
    by the extraction step) right next to its logs -- the authoritative
    record of which project, file, and line it came from, and what
    toolchain version was actually resolved for it. Reading that is what
    lets two blocks that happen to share a project name stay distinct here,
    rather than one silently overwriting the other's entry.
    """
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
            # Normalized so this matches toolchain_update_unpin.py's manifest
            # ("file") and toolchain_update_lint_variable_output.py's
            # candidates ("rst_file") for the same source file -- see
            # _common.normalize_path.
            rst_file = normalize_path(block.rst_file)
            key = block_key(rst_file, block.line_start)
            if key in mapping:
                continue  # same block, found via a second log name
            try:
                line = directive_line(rst_file, block.line_start, file_cache)
            except (FileNotFoundError, ValueError) as e:
                print(f"warning: couldn't resolve the directive line for "
                      f"{rst_file}:{block.line_start} ({e}) -- falling back to "
                      f"the raw line_start. toolchain_update_apply.py may not be able "
                      f"to match this example to an unpin manifest entry.")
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
                # The checker's own verdict for the block on this side, read
                # from block_checks.json: status_ok already folds in what
                # the block *expects* (an ada-expect-compile-error block
                # whose build fails is ok; one whose build succeeds is not).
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
    """How the checker's verdict moved between the two sides.

    ``regression``: passed under REF, fails under DUT. ``improvement``:
    failed under REF, passes under DUT -- an example that was broken as
    published (or pinned for a failure that the candidate no longer has)
    and now works; the diff is good news, not a regression, unless the
    prose describes the old failure. ``output_differs``: the checker is
    satisfied on both sides and only the recorded output differs (the usual
    case: addresses, reworded messages). ``still_failing``: the checker
    fails on both sides and the output differs. ``unknown``: no checker
    record on at least one side.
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
            " This block carries the ada-run-expect-variable-output class, so a "
            "run-stage difference was expected by the content author; check that "
            "the difference is of that kind and nothing more." if expect_variable else "")
        kind_hint = {
            "regression": " The checker passed this block under REF and fails it under DUT: "
                          "a regression, to be fixed in the example or pinned.",
            "improvement": " The checker FAILED this block under REF and passes it under DUT: "
                           "the example was broken (or pinned for a failure the candidate no "
                           "longer has) and now works. That is normally 'ignored_diff' -- the "
                           "example passes from now on, and a pin it had is dropped -- unless "
                           "the prose describes the old failure, in which case a content "
                           "author has to decide.",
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
                    f"Output differs for {project} ({rst_file}:{line}). Compare the "
                    f"ref/ and dut/ logs under this run's directory side by side (see "
                    f"the residual_diff recorded under diffs.{first_failed_stage} above "
                    f"for a start). If the difference is a benign variation (a printed "
                    f"pointer address, a random number, and so on), record that as the "
                    f"decision. If it looks like a real regression, record 'failed': the "
                    f"Apply step then pins the REF version for this block, which also "
                    f"replaces any button on it with no_button (the checker only allows "
                    f"pins on no_button blocks), so the example stops being interactive "
                    f"on the published page. If a fix to the example's code was recorded "
                    f"(shown above the instructions), 'fixed' accepts it instead of a pin. "
                    f"Or park it as 'needs investigation'; it stays pending until decided."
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
    """``<kind>.run.yaml`` as written by toolchain_update_run.sh, if present."""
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
        print(f"{total_failed} example(s) need review -- see RUNBOOK.md's step 8, "
              f"then run toolchain_update_recompute_report.py (step 9) before checking "
              f"the decision again.")

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
