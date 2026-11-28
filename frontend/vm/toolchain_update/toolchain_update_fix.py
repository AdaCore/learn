#! /usr/bin/env python3

"""Fix an example instead of pinning it: snapshot, check, record, revert.

RUNBOOK.md step 8's first-pass verdict has two outcomes for a difference
that is not benign: pin the example to the toolchain it still works with,
or fix the example so it works with the candidate. A newer compiler often
rejects something an older one let through (Ada 2022 syntax it only now
checks properly, a formal package actual that needs named notation, a
literal function that must be a primitive), and the right answer to that is
usually a small change to the example's code, not a pin that freezes it on
an old compiler and takes its button away. This script is the bookkeeping
around such a change, so that it is checked, recorded, reviewable and
reversible exactly like a pin decision:

``snapshot``
    Records the block's current text (directive line to the end of its
    body) in ``examples.yaml`` *before* anything is edited. Must come first;
    it is what ``revert`` restores. By default that is the example's own
    block; when the faulty code lives in an *earlier* block of the same
    project (a project is built from every block that shares its
    ``project=``, so a declaration block's error surfaces in the client
    block the pipeline checked), name that block with ``--block-line`` (and
    ``--block-rst`` if it is in another file). The check still runs on the
    example's own block, which builds the whole project.
``check``
    Runs the pipeline's own checker on the example's block -- together with
    the earlier blocks of the same project it is built from, in a scratch
    copy of the file -- under the candidate (DUT) toolchain, by putting the
    DUT ``bin`` directories first on ``PATH`` for that run only -- ``toolchain.ini`` and the VM's default
    links are not touched, and the pipeline's own ``selected`` links are
    cleared afterwards, so nothing is left behind for the preflight check to
    complain about. The block's own pin, if it has one, is overridden the
    same way: the point is to learn whether the *fixed* code works with the
    candidate. Prints the checker's logs and writes a small ``check.yaml``.
``record``
    Stores the fixed text, a diff against the snapshot, the check result,
    a description, and sets the first-pass verdict to ``fixed``. Refuses if
    the check did not pass: a fix that doesn't work is not a fix, and the
    fallback is ``revert`` followed by a pin. The lines the fix added or
    removed go into the run's edit ledger (see ``_common.EditLedger``), so
    every later line number in the same file still finds its block.
``verdict``
    Writes the first-pass verdict (``ai_verdict``/``ai_confidence``/
    ``ai_reasoning``) of one example, through the same atomic write every
    other script uses, so the AI session never edits ``examples.yaml`` by
    hand. Where a difference is benign or a regression that will not be
    fixed, this is the only step 8 command an example needs.
``revert``
    Puts the snapshot back, for one example or for every recorded fix
    (``--all``): a reviewer who decides ``failed`` instead of ``fixed``
    gets this from the apply step; an aborted update gets it from RUNBOOK.md
    step 9, so that an abort still leaves no trace in ``content/``.

The check is against the candidate only. If the update is accepted, the
candidate becomes the default the fixed example runs under; if it is
aborted, every fix is reverted along with everything else, so nothing the
old default never saw survives.

Usage (on the VM, from the repository root, venv active):
    toolchain_update_fix.py snapshot --examples E --key K [--block-line N [--block-rst FILE]]
    toolchain_update_fix.py check    --examples E --key K --toolchain-ini INI \\
        --dut-gnat V --dut-gnatprove V --dut-gprbuild V [--max-columns N]
    toolchain_update_fix.py record   --examples E --key K --description TEXT \\
        [--note-for-reviewer TEXT] [--confidence 0.9]
    toolchain_update_fix.py revert   --examples E (--key K | --all)
    toolchain_update_fix.py verdict  --examples E --key K --verdict ignored_diff|failed \\
        --confidence 0.9 --reasoning TEXT
    toolchain_update_fix.py verdict  --examples E --batch verdicts.json
"""

from __future__ import annotations

import argparse
import difflib
import glob
import json
import os
import re
import shutil
import subprocess
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from _common import (  # noqa: E402
    TOOLS, EditLedger, atomic_write_yaml, block_file_range, example_label, find_directive_index,
    fix_record, load_yaml, normalize_path, read_ini, repo_root, utc_now_iso,
)

CHECK_FILENAME = "check.yaml"


# ---------------------------------------------------------------------------
# Locating the block
# ---------------------------------------------------------------------------

def find_example(examples: list[dict], key: str) -> dict:
    for e in examples:
        if e.get("key") == key:
            return e
    raise SystemExit(f"error: no example with key {key!r} in examples.yaml")


def fixed_block_location(example: dict) -> tuple[str, int]:
    """``(rst_file, original directive line)`` of the block a fix edits: the
    one named in the fix record, else the example's own."""
    fix = example.get("judgment", {}).get("fix") or {}
    return (normalize_path(fix.get("block_rst") or example["rst_file"]),
            int(fix.get("block_line") or example["line"]))


def current_block(example: dict, ledger: EditLedger,
                  location: tuple[str, int] | None = None) -> tuple[str, list[str], int, int]:
    """``(rst_file, file lines, start, end)`` of a block as it is now.

    ``location`` is ``(rst_file, original directive line)``; it defaults to
    the block the example's fix edits (see ``fixed_block_location``).
    """
    rst_file, original_line = location or fixed_block_location(example)
    if not os.path.isfile(rst_file):
        raise SystemExit(f"error: {rst_file} not found")
    with open(rst_file, "r", encoding="utf-8") as f:
        lines = f.readlines()
    directive_index = ledger.adjusted(rst_file, original_line) - 1
    if directive_index >= len(lines) or not lines[directive_index].lstrip().startswith(".. code::"):
        raise SystemExit(f"error: {rst_file}:{directive_index + 1} is not a '.. code::' line "
                         f"(recorded line {original_line}, adjusted by the edit ledger)")
    start, end = block_file_range(lines, directive_index)
    return rst_file, lines, start, end


# ---------------------------------------------------------------------------
# snapshot / record / revert
# ---------------------------------------------------------------------------

def snapshot_example(example: dict, ledger: EditLedger,
                     block_rst: str | None, block_line: int | None) -> None:
    if fix_record(example) is not None:
        raise SystemExit(f"error: {example_label(example)} already has a recorded fix; "
                         f"revert it first if you want to start over")
    location = (normalize_path(block_rst or example["rst_file"]), block_line or example["line"])
    rst_file, lines, start, end = current_block(example, ledger, location)
    example.setdefault("judgment", {})["fix"] = {
        "snapshot_timestamp": utc_now_iso(),
        "block_rst": rst_file if rst_file != normalize_path(example["rst_file"]) else None,
        "block_line": location[1] if location[1] != example["line"] else None,
        "original_lines": lines[start:end],
        "fixed_lines": None,
        "description": None,
        "note_for_reviewer": None,
        "diff": None,
        "dut_check": None,
        "timestamp": None,
        "reverted": False,
    }
    print(f"snapshot of {example_label(example)}: {end - start} line(s) "
          f"({rst_file}:{start + 1}-{end}). Edit the block now, then run 'check'.")


def record_example(example: dict, ledger: EditLedger, run_dir: str, description: str,
                   note: str | None, confidence: float) -> None:
    fix = fix_record(example)
    if fix is None or fix.get("original_lines") is None:
        raise SystemExit(f"error: no snapshot for {example_label(example)}; run 'snapshot' "
                         f"before editing")
    check = load_yaml(os.path.join(check_dir(run_dir, example), CHECK_FILENAME), default=None)
    if check is None:
        raise SystemExit("error: no check result found; run 'check' first")
    if not check.get("status_ok"):
        raise SystemExit("error: the last check did not pass; a fix that does not work with "
                         "the candidate is not recorded. Improve it and re-run 'check', or "
                         "'revert' and let the example be pinned.")
    rst_file, lines, start, end = current_block(example, ledger)
    fixed = lines[start:end]
    original = fix["original_lines"]
    if fixed == original:
        raise SystemExit("error: the block is identical to the snapshot; nothing to record")
    diff = "".join(difflib.unified_diff(original, fixed, fromfile="original", tofile="fixed", n=2))
    fix.update({
        "fixed_lines": fixed,
        "description": description,
        "note_for_reviewer": note,
        "diff": diff,
        "dut_check": {k: check[k] for k in ("timestamp", "toolchain", "status_ok", "checks", "logs")
                      if k in check},
        "timestamp": utc_now_iso(),
    })
    ledger.record(rst_file, fixed_block_location(example)[1], len(fixed) - len(original), "fix")
    judgment = example["judgment"]
    judgment["ai_verdict"] = "fixed"
    judgment["ai_confidence"] = confidence
    # The first-pass analysis of the difference is kept; the fix is a
    # consequence of it, not a replacement for it.
    earlier = (judgment.get("ai_reasoning") or "").strip()
    judgment["ai_reasoning"] = f"Fixed: {description}" + (f" (Analysis: {earlier})" if earlier else "")
    print(f"recorded fix for {example_label(example)} ({len(original)} -> {len(fixed)} lines); "
          f"first-pass verdict set to 'fixed'. It still goes to review.")


def revert_example(example: dict, ledger: EditLedger) -> tuple[bool, str | None]:
    """Put the snapshot back. Returns (reverted, reason-if-not)."""
    fix = fix_record(example)
    if fix is None or fix.get("original_lines") is None:
        return False, "no recorded fix"
    rst_file, lines, start, end = current_block(example, ledger)
    current = lines[start:end]
    if fix.get("fixed_lines") is not None and current != fix["fixed_lines"]:
        return False, "the block no longer matches the recorded fixed text; leaving it alone"
    lines[start:end] = fix["original_lines"]
    with open(rst_file, "w", encoding="utf-8") as f:
        f.writelines(lines)
    # Only a *recorded* fix put its line delta into the ledger; an edit
    # abandoned before 'record' never did, so reverting it must not add a
    # compensating entry either, or every later block in the file would be
    # looked up at the wrong line.
    if fix.get("fixed_lines") is not None:
        ledger.record(rst_file, fixed_block_location(example)[1],
                      len(fix["original_lines"]) - len(current), "fix reverted")
    had_fix = fix.get("fixed_lines") is not None
    fix["reverted"] = True
    fix["reverted_timestamp"] = utc_now_iso()
    if example["judgment"].get("ai_verdict") == "fixed":
        example["judgment"]["ai_verdict"] = "failed"
        example["judgment"]["ai_reasoning"] = (
            f"(fix reverted) {example['judgment'].get('ai_reasoning') or ''}".strip())
    # 'record' leaves status alone (status follows the reviewer's decision,
    # set by record_review_decision); it is 'fixed' here only when a
    # reviewed-and-accepted fix is being reverted by an aborted update.
    if example.get("status") == "fixed":
        example["status"] = "failed"
    if had_fix:
        print(f"reverted the fix of {example_label(example)} ({rst_file}:{start + 1})")
    else:
        print(f"restored the snapshot of {example_label(example)} ({rst_file}:{start + 1}); "
              f"no fix had been recorded")
    return True, None


# ---------------------------------------------------------------------------
# check
# ---------------------------------------------------------------------------

def _project_of(lines: list[str], directive_index: int) -> str | None:
    m = re.search(r"\bproject=(\S+)", lines[directive_index])
    return m.group(1) if m else None


def check_dir(run_dir: str, example: dict) -> str:
    base = os.path.basename(example["rst_file"]).replace(".rst", "")
    return os.path.join(run_dir, "fix_checks", f"{base}_{example['line']}")


def course_max_columns(frontend_dir: str, rst_file: str) -> int:
    """The ``--max-columns`` the Makefile uses for this file's course, or 0.

    Read from the Makefile's per-course test targets so a fix is checked
    against the same line-length limit the real test run applies.
    """
    m = re.search(r"/content/courses/([^/]+)/", rst_file)
    if not m:
        return 0
    course = m.group(1)
    try:
        with open(os.path.join(frontend_dir, "Makefile"), "r", encoding="utf-8") as f:
            makefile = f.read()
    except OSError:
        return 0
    target = re.search(
        rf"^test_content_courses_{re.escape(course)}:.*?MAX_SRC_COLUMNS := (\d+)",
        makefile, re.MULTILINE | re.DOTALL)
    return int(target.group(1)) if target else 0


def clear_selected_links(toolchain_ini: str) -> None:
    config = read_ini(toolchain_ini)
    selected = config["toolchain_path"]["selected"].strip()
    for tool in TOOLS:
        link = os.path.join(selected, tool)
        if os.path.islink(link):
            os.unlink(link)


def check_example(example: dict, ledger: EditLedger, run_dir: str, toolchain_ini: str,
                  versions: dict[str, str], max_columns: int | None) -> bool:
    root = repo_root(__file__)
    frontend = os.path.join(root, "frontend")
    config = read_ini(toolchain_ini)
    toolchain_root = config["toolchain_path"]["root"].strip()
    bins = []
    for tool, version in versions.items():
        install = os.path.join(toolchain_root, tool, version)
        if not os.path.isdir(install):
            raise SystemExit(f"error: {tool} {version} is not installed at {install}")
        bins.append(os.path.join(install, "bin"))

    rst_file, lines, start, end = current_block(
        example, ledger, (normalize_path(example["rst_file"]), example["line"]))

    # The checker is run on a scratch copy of the .rst that holds only this
    # project's blocks up to and including the example's own, each
    # separated by a line of prose. A project is built from every block
    # that shares its ``project=``, in order, so the example's block alone
    # is not a buildable unit when a declaration block precedes it -- and
    # the checker's ``--code-block-at`` option deactivates every other
    # block, which is exactly what makes it unusable here. Blocks after the
    # example's are left out, as they were when the full run checked it.
    from rst_code_example_pipeline import blocks as rst_blocks
    own = None
    project_blocks: list[tuple[int, int]] = []
    for block in rst_blocks.Block.get_blocks_from_rst(rst_file, "".join(lines)):
        if not isinstance(block, rst_blocks.CodeBlock):
            continue
        try:
            d = find_directive_index(lines, block.line_start)
        except ValueError:
            continue
        if d == start:
            own = block
        if d <= start and own is None and block.project == _project_of(lines, start):
            project_blocks.append(block_file_range(lines, d))
        elif d == start:
            project_blocks.append((start, end))
    if own is None:
        raise SystemExit("error: the pipeline's parser does not see a block at the directive")
    if max_columns is None:
        max_columns = course_max_columns(frontend, rst_file)
    build_dir = check_dir(run_dir, example)
    shutil.rmtree(build_dir, ignore_errors=True)
    os.makedirs(build_dir)
    scratch_rst = os.path.join(build_dir, os.path.basename(rst_file))
    pin_re = re.compile(r"\s+(?:gnat|gnatprove|gprbuild)=\S+")
    with open(scratch_rst, "w", encoding="utf-8") as f:
        for i, (b_start, b_end) in enumerate(project_blocks):
            f.write(f"Block {i + 1} of {len(project_blocks)} of this project.\n\n")
            # Pins come off in the scratch copy, as RUNBOOK step 2 takes
            # them off for the DUT run: the checker chooses its gnatprove
            # switches from the version a block *declares*, so a block
            # still pinned to an old version would be run with that
            # version's switches against the candidate on PATH.
            f.write(pin_re.sub("", lines[b_start]))
            f.writelines(lines[b_start + 1:b_end])
            if not lines[b_end - 1].endswith("\n"):
                f.write("\n")
            f.write("\n")
        f.write("End of the scratch file.\n")

    env = dict(os.environ)
    env["PATH"] = ":".join(bins + [env.get("PATH", "")])
    env["PYTHONPATH"] = ":".join(p for p in (env.get("PYTHONPATH"), "sphinx") if p)
    env["PYTHONUNBUFFERED"] = "1"
    cmd = [sys.executable, "tests/compile_blocks.py", "--keep_files", "-B", build_dir]
    if max_columns:
        cmd += ["--max-columns", str(max_columns)]
    cmd.append(scratch_rst)
    print(f"checking {example_label(example)} under "
          + " ".join(f"{t}={v}" for t, v in versions.items())
          + f" (max columns {max_columns or 'unlimited'}; {len(project_blocks)} block(s) of "
          f"project {own.project} in the scratch copy)")
    print("$ " + " ".join(cmd))
    try:
        result = subprocess.run(cmd, cwd=frontend, env=env, capture_output=True, text=True)
    finally:
        clear_selected_links(toolchain_ini)
    checker_output = result.stdout + result.stderr
    print(checker_output.rstrip())

    # The checker's own record for the block: the last block of the scratch
    # copy is the example's.
    status_ok = None
    checks: dict[str, bool | None] = {}
    logs: dict[str, str] = {}
    block_dir = None
    last_line_start = -1
    for info_path in glob.glob(os.path.join(build_dir, "**", "block_info.json"), recursive=True):
        with open(info_path, "r", encoding="utf-8") as f:
            info = json.load(f)
        if normalize_path(info.get("rst_file", "")) == normalize_path(scratch_rst) and \
                info.get("line_start", -1) > last_line_start:
            last_line_start = info["line_start"]
            block_dir = os.path.dirname(info_path)
    if block_dir is not None:
        checks_path = os.path.join(block_dir, "block_checks.json")
        if os.path.isfile(checks_path):
            with open(checks_path, "r", encoding="utf-8") as f:
                record = json.load(f)
            status_ok = bool(record.get("status_ok"))
            checks = {name: c.get("status_ok") for name, c in record.get("checks", {}).items()}
        for log in ("build.log", "run.log", "prove.log"):
            path = os.path.join(block_dir, log)
            if os.path.isfile(path):
                logs[log.split(".")[0]] = path
                with open(path, "r", encoding="utf-8", errors="replace") as f:
                    print(f"--- {log} ---\n{f.read().rstrip()}")
    if status_ok is None:
        print("warning: the checker left no result for this block; "
              "treating the check as failed")
        status_ok = False
    ok = status_ok and result.returncode == 0
    atomic_write_yaml(os.path.join(build_dir, CHECK_FILENAME), {
        "timestamp": utc_now_iso(),
        "toolchain": versions,
        "max_columns": max_columns,
        "exit_status": result.returncode,
        "status_ok": ok,
        "checks": checks,
        "logs": logs,
        "block_dir": block_dir,
    })
    print(f"\ncheck {'PASSED' if ok else 'FAILED'} (checker exit {result.returncode}, "
          f"block status_ok {status_ok}); result in {build_dir}/{CHECK_FILENAME}")
    return ok


# ---------------------------------------------------------------------------

def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = parser.add_subparsers(dest="command", required=True)

    def common(p: argparse.ArgumentParser, key_required: bool = True) -> None:
        p.add_argument("--examples", required=True, help="examples.yaml of the run")
        p.add_argument("--key", required=key_required, help="the example's key")

    p_snapshot = sub.add_parser("snapshot", help="record the block's text before editing it")
    common(p_snapshot)
    p_snapshot.add_argument("--block-line", type=int,
                            help="directive line of the block to edit, when it is not the "
                                 "example's own (an earlier block of the same project)")
    p_snapshot.add_argument("--block-rst", help="that block's .rst file, if not the example's")
    p_check = sub.add_parser("check", help="run the checker on the block under the DUT toolchain")
    common(p_check)
    p_check.add_argument("--toolchain-ini", required=True)
    for tool in TOOLS:
        p_check.add_argument(f"--dut-{tool}", required=True)
    p_check.add_argument("--max-columns", type=int,
                         help="line-length limit (default: the Makefile's value for the course)")
    p_record = sub.add_parser("record", help="record the fix after a passing check")
    common(p_record)
    p_record.add_argument("--description", required=True,
                          help="what was changed and why, for the reviewer and the record")
    p_record.add_argument("--note-for-reviewer",
                          help="e.g. prose nearby that may need a matching edit by hand")
    p_record.add_argument("--confidence", type=float, default=0.9,
                          help="confidence in the proposed fix (default: %(default)s)")
    p_verdict = sub.add_parser("verdict", help="record first-pass verdicts (one, or a batch)")
    common(p_verdict, key_required=False)
    p_verdict.add_argument("--verdict", choices=["ignored_diff", "failed"])
    p_verdict.add_argument("--confidence", type=float)
    p_verdict.add_argument("--reasoning")
    p_verdict.add_argument("--batch", help="JSON file mapping an example key to "
                           "{\"verdict\": ..., \"confidence\": ..., \"reasoning\": ...}; "
                           "avoids quoting long reasoning texts on the command line")
    p_revert = sub.add_parser("revert", help="restore the snapshot")
    common(p_revert, key_required=False)
    p_revert.add_argument("--all", action="store_true", help="every recorded fix in the run")
    args = parser.parse_args()

    data = load_yaml(args.examples, default=None)
    if data is None:
        raise SystemExit(f"error: {args.examples} not found")
    examples = data["examples"]
    run_dir = os.path.dirname(os.path.abspath(args.examples))
    ledger = EditLedger(run_dir)

    if args.command == "snapshot":
        snapshot_example(find_example(examples, args.key), ledger, args.block_rst, args.block_line)
    elif args.command == "check":
        versions = {tool: getattr(args, f"dut_{tool}") for tool in TOOLS}
        ok = check_example(find_example(examples, args.key), ledger, run_dir,
                           args.toolchain_ini, versions, args.max_columns)
        return 0 if ok else 1
    elif args.command == "record":
        record_example(find_example(examples, args.key), ledger, run_dir, args.description,
                       args.note_for_reviewer, args.confidence)
    elif args.command == "verdict":
        if args.batch:
            with open(args.batch, "r", encoding="utf-8") as f:
                batch = json.load(f)
        elif args.key and args.verdict and args.confidence is not None and args.reasoning:
            batch = {args.key: {"verdict": args.verdict, "confidence": args.confidence,
                                "reasoning": args.reasoning}}
        else:
            parser.error("verdict needs --batch FILE, or --key, --verdict, --confidence and "
                         "--reasoning")
        for key, v in batch.items():
            e = find_example(examples, key)
            if e.get("disposition") != "escalated_to_human":
                raise SystemExit(f"error: {example_label(e)} was not escalated; nothing to decide")
            if v["verdict"] not in ("ignored_diff", "failed"):
                raise SystemExit(f"error: {key}: verdict must be ignored_diff or failed")
            e["judgment"]["ai_verdict"] = v["verdict"]
            e["judgment"]["ai_confidence"] = float(v["confidence"])
            e["judgment"]["ai_reasoning"] = v["reasoning"]
            print(f"verdict for {example_label(e)}: {v['verdict']} ({v['confidence']})")
    elif args.command == "revert":
        if not args.all and not args.key:
            parser.error("revert needs --key or --all")
        targets = [e for e in examples if fix_record(e) is not None] if args.all \
            else [find_example(examples, args.key)]
        reverted = 0
        for e in targets:
            ok, reason = revert_example(e, ledger)
            if ok:
                reverted += 1
            else:
                print(f"not reverted: {example_label(e)}: {reason}")
        print(f"reverted {reverted} fix(es).")
    atomic_write_yaml(args.examples, data)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
