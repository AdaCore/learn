#! /usr/bin/env python3

"""Apply a reviewed toolchain update.

Use the final example decisions and the unpin manifest to apply or remove
pins, update the defaults, and record the results in ``report.yaml``.
Apply changes only when the report permits the update and no review is
pending. The edit ledger maps recorded block locations after edits.
"""

from __future__ import annotations

import argparse
import os
import re
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from _common import (  # noqa: E402
    TOOLS, VARIABLE_OUTPUT_CLASS, EditLedger, atomic_write_yaml, block_checksum_at,
    example_label, fix_record, ini_toolchain_list, load_yaml, pending_examples, read_ini,
    set_default_versions, set_ini_values, utc_now_iso,
)
from toolchain_update_fix import revert_example  # noqa: E402

PROJECT_TOKEN_RE = re.compile(r"\bproject=")
CLASS_LINE_RE = re.compile(r"(\s*):class:\s*(.*)")
OPTION_LINE_RE = re.compile(r"\s*:[\w-]+:")
BUTTON_TOKEN_RE = re.compile(r"\s+(\S+?)_button\b")
DIRECTIVE_INDENT_RE = re.compile(r"^(\s*)\.\. code::")

# Pins require no_button. Add the equivalent class to preserve the check.
BUTTON_EQUIVALENT_CLASS = {
    "run": "ada-run",
    "compile": "ada-compile",
    "prove": "ada-prove",
    "prove_flow": "ada-prove-flow",
    "prove_flow_report_all": "ada-prove-flow-report-all",
    "prove_report_all": "ada-prove-report-all",
}


# The same pairs read the other way, in the order buttons are written back
# onto a directive (the order content/ itself uses: compile before prove).
BUTTON_FOR_CLASS = {cls: button for button, cls in BUTTON_EQUIVALENT_CLASS.items()}
BUTTON_ORDER = ["compile", "run", "prove", "prove_flow", "prove_flow_report_all",
                "prove_report_all"]


def _restore_buttons(lines: list[str], directive_index: int) -> list[str]:
    """Turn a ``no_button`` block's equivalent classes back into buttons.

    Reads the ``:class:`` line, maps every class that stands in for a
    button back to that button, writes the buttons where ``no_button``
    stood and removes those classes (deleting the ``:class:`` line if
    nothing else is on it). Returns the buttons written, in order; an empty
    list means the directive was left alone (no ``no_button``, or no
    equivalent class to turn back).
    """
    line = lines[directive_index]
    if not re.search(r"\s+no_button\b", line):
        return []
    class_index = directive_index + 1
    class_match = CLASS_LINE_RE.match(lines[class_index]) if class_index < len(lines) else None
    if not class_match:
        return []
    classes = [c.strip() for c in class_match.group(2).split(",") if c.strip()]
    buttons = [b for b in BUTTON_ORDER if BUTTON_EQUIVALENT_CLASS[b] in classes]
    if not buttons:
        return []
    lines[directive_index] = re.sub(
        r"\s+no_button\b", " " + " ".join(b + "_button" for b in buttons), line, count=1)
    _edit_classes(lines, directive_index, remove=[BUTTON_EQUIVALENT_CLASS[b] for b in buttons])
    return buttons


# The run's edit ledger; set in main() once the run directory is known.
LEDGER: EditLedger


def _body_indent(lines: list[str], directive_index: int) -> str:
    """Return the body indentation required for a new ``:class:`` option.

    Docutils reads a more deeply indented option as a directive argument.
    """
    for line in lines[directive_index + 1:]:
        if not line.strip():
            continue
        if OPTION_LINE_RE.match(line):
            continue
        return line[:len(line) - len(line.lstrip())]
    return DIRECTIVE_INDENT_RE.match(lines[directive_index]).group(1) + "    "


def _edit_classes(lines: list[str], directive_index: int,
                  add: list[str] = (), remove: list[str] = ()) -> bool:
    """Add/remove classes on the block's ``:class:`` line, in place.

    Creates the line (right after the directive, at the body's indent) when
    needed and deletes it when it ends up empty. Returns True when a line was
    *inserted*, so the caller can record the shift for later edits.
    """
    class_index = directive_index + 1
    class_match = CLASS_LINE_RE.match(lines[class_index]) if class_index < len(lines) else None
    classes = [c.strip() for c in class_match.group(2).split(",") if c.strip()] if class_match else []
    new_classes = [c for c in classes if c not in remove]
    new_classes += [c for c in add if c not in new_classes]
    if new_classes == classes:
        return False
    if class_match:
        if new_classes:
            lines[class_index] = f"{class_match.group(1)}:class: {', '.join(new_classes)}\n"
        else:
            del lines[class_index]
        return False
    lines.insert(class_index, f"{_body_indent(lines, directive_index)}:class: {', '.join(new_classes)}\n")
    return True


def _strip_pins(line: str) -> tuple[str, list[str]]:
    removed = []
    for tool in TOOLS:
        pattern = re.compile(rf"\s+{tool}=\S+")
        if pattern.search(line):
            removed.append(tool)
            line = pattern.sub("", line)
    return line, removed


def _replace_buttons(line: str) -> tuple[str, list[str]]:
    """Turn every ``<x>_button`` on a directive line into a single ``no_button``.

    Returns the new line and the buttons that were there before (empty if
    the line already had only ``no_button`` or no button at all, in which
    case the line is returned unchanged).
    """
    buttons = BUTTON_TOKEN_RE.findall(line)
    if not buttons or buttons == ["no"]:
        return line, []
    first = BUTTON_TOKEN_RE.search(line)
    assert first is not None
    new_line = line[:first.start()] + " no_button" + BUTTON_TOKEN_RE.sub("", line[first.end():])
    return new_line, buttons


def _read_directive(rst_file: str, line_no: int, what: str) -> tuple[list[str], int] | None:
    if not os.path.isfile(rst_file):
        print(f"warning: {rst_file} not found -- cannot {what}")
        return None
    with open(rst_file, "r", encoding="utf-8") as f:
        lines = f.readlines()
    idx = line_no - 1
    if idx >= len(lines) or not lines[idx].lstrip().startswith(".. code::"):
        print(f"warning: {rst_file}:{line_no} is no longer a '.. code::' line -- cannot {what}")
        return None
    return lines, idx


def drop_pin(unpin_entry: dict) -> tuple[bool, str | None, list[str]]:
    """Drop the pin restore.py put back, if the block is still the one that
    was tested, and give the block back the buttons its classes stand for.

    Returns ``(dropped, reason-if-not, buttons restored)``.
    """
    rst_file = unpin_entry["file"]
    line_no = LEDGER.adjusted(rst_file, unpin_entry["line"])
    read = _read_directive(rst_file, line_no, "drop its pin")
    if read is None:
        return False, "directive line missing", []
    lines, idx = read
    current = lines[idx].rstrip("\n")
    if current != unpin_entry["original_line"]:
        print(f"warning: {rst_file}:{line_no} no longer matches the restored pinned "
              f"line -- leaving it alone.\n  expected: {unpin_entry['original_line']}\n"
              f"  found:    {current}")
        return False, "directive line changed", []

    recorded = unpin_entry.get("block_checksum")
    if recorded:
        current_checksum = block_checksum_at(rst_file, line_no)
        if current_checksum != recorded:
            print(f"warning: {rst_file}:{line_no}: the block's body changed since the "
                  f"comparison ran (checksum differs) -- keeping its pin, since the "
                  f"result doesn't describe this code anymore.")
            return False, "block body changed since the run", []

    new_line, _removed = _strip_pins(current)
    lines[idx] = new_line + "\n"
    lines_before = len(lines)
    buttons = _restore_buttons(lines, idx)
    if len(lines) != lines_before:
        # The whole :class: line went away with the last equivalent class.
        LEDGER.record(rst_file, unpin_entry["line"], len(lines) - lines_before, "class line removed")
    with open(rst_file, "w", encoding="utf-8") as f:
        f.writelines(lines)
    note = f" (restored {', '.join(b + '_button' for b in buttons)})" if buttons else ""
    print(f"dropped pin at {rst_file}:{unpin_entry['line']}{note}")
    return True, None, buttons


def add_pin(rst_file: str, line_no: int, project: str,
            versions: dict[str, str]) -> tuple[bool, list[str]]:
    """Pin the block at the recorded directive line.

    Return whether the pin was written and which buttons were replaced.
    """
    original_line = line_no
    line_no = LEDGER.adjusted(rst_file, line_no)
    read = _read_directive(rst_file, line_no, f"add a pin for {project}")
    if read is None:
        return False, []
    lines, idx = read
    line = lines[idx].rstrip("\n")

    line, buttons_before = _replace_buttons(line)
    tokens = " ".join(f"{tool}={version}" for tool, version in versions.items())
    if PROJECT_TOKEN_RE.search(line):
        new_line = PROJECT_TOKEN_RE.sub(f"{tokens} project=", line, count=1)
    else:
        new_line = f"{line} {tokens}"

    lines[idx] = new_line + "\n"
    classes = [BUTTON_EQUIVALENT_CLASS[b] for b in buttons_before if b in BUTTON_EQUIVALENT_CLASS]
    unknown = [b for b in buttons_before if b not in BUTTON_EQUIVALENT_CLASS]
    if unknown:
        print(f"warning: {rst_file}:{line_no}: no class is known to stand in for "
              f"{', '.join(b + '_button' for b in unknown)}; the check it asked for is lost")
    if _edit_classes(lines, idx, add=classes):
        LEDGER.record(rst_file, original_line, 1, "class line")
    with open(rst_file, "w", encoding="utf-8") as f:
        f.writelines(lines)
    note = (f" (replaced {', '.join(b + '_button' for b in buttons_before)} with no_button"
            + (f", check kept through :class: {', '.join(classes)}" if classes else "") + ")") \
        if buttons_before else ""
    # Printed with the line number the reviewer knows (the one in
    # examples.yaml and report.yaml), not the shifted one.
    print(f"pinned {project} ({tokens}) at {rst_file}:{original_line}{note}")
    return True, buttons_before


def set_variable_output_class(rst_file: str, line_no: int, project: str, add: bool) -> bool:
    """Add or remove the variable-output class at the recorded directive."""
    what = f"{'add' if add else 'remove'} the variable-output class for {project}"
    original_line = line_no
    line_no = LEDGER.adjusted(rst_file, line_no)
    read = _read_directive(rst_file, line_no, what)
    if read is None:
        return False
    lines, directive_index = read
    if add:
        inserted = _edit_classes(lines, directive_index, add=[VARIABLE_OUTPUT_CLASS])
    else:
        inserted = _edit_classes(lines, directive_index, remove=[VARIABLE_OUTPUT_CLASS])
    if inserted:
        LEDGER.record(rst_file, original_line, 1, "class line")
    with open(rst_file, "w", encoding="utf-8") as f:
        f.writelines(lines)
    print(f"{'added' if add else 'removed'} {VARIABLE_OUTPUT_CLASS} on {project} "
          f"at {rst_file}:{original_line}")
    return True


def bump_default_version(toolchain_ini: str, versions: dict[str, str]) -> None:
    # [toolchains] must list the version being promoted to default; add it
    # if it isn't there yet (edited in place, formatting preserved).
    config = read_ini(toolchain_ini)
    additions: dict[str, str] = {}
    for tool, version in versions.items():
        existing = ini_toolchain_list(config, tool)
        if version not in existing:
            additions[tool] = "  ".join(existing + [version])
    if additions:
        set_ini_values(toolchain_ini, "toolchains", additions)
    set_default_versions(toolchain_ini, versions)


def tools_to_pin(example: dict, fallback_ref: dict[str, str]) -> dict[str, str]:
    """Return the REF versions for tools that differed between runs.

    Use all REF defaults if the comparison supplies no version differences.
    """
    ref_tc = example.get("ref_toolchain") or {}
    dut_tc = example.get("dut_toolchain") or {}
    if ref_tc and dut_tc:
        differing = {tool: ref_tc[tool][1] for tool in TOOLS
                     if tool in ref_tc and tool in dut_tc and ref_tc[tool][1] != dut_tc[tool][1]}
        if differing:
            return differing
    return dict(fallback_ref)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--report", required=True)
    parser.add_argument("--examples", required=True)
    parser.add_argument("--unpin-manifest", required=True)
    parser.add_argument("--toolchain-ini", required=True)
    for tool in TOOLS:
        parser.add_argument(f"--dut-{tool}", required=True)
    for tool in TOOLS:
        parser.add_argument(f"--ref-{tool}", required=True,
                            help=f"REF {tool} version -- the fallback pin for examples that "
                                 f"weren't previously pinned but fail under the DUT")
    parser.add_argument("--variable-output-candidates",
                        help="YAML suggestions with 'confirmed: true' for changes to apply")
    args = parser.parse_args()

    report = load_yaml(args.report, default={})
    decision = report.get("summary", {}).get("decision")
    if decision != "proceed":
        print(f"decision is '{decision}', not 'proceed' -- applying nothing. "
              f"A failed/undecided update makes no content changes, as required.")
        return 0

    examples_data = load_yaml(args.examples, default={"examples": []})
    examples = examples_data["examples"]
    global LEDGER
    LEDGER = EditLedger(os.path.dirname(os.path.abspath(args.examples)))
    pending = pending_examples(examples)
    if pending:
        print(f"error: {len(pending)} example(s) still need a final review decision:",
              file=sys.stderr)
        for e in pending:
            print(f"  - {example_label(e)}", file=sys.stderr)
        return 1

    manifest = load_yaml(args.unpin_manifest, default={"unpinned": []})["unpinned"]
    # Match manifest and comparison records by normalized file and directive line.
    by_file_line_unpinned = {(e["file"], e["line"]): e for e in manifest}

    ref_versions = {tool: getattr(args, f"ref_{tool}") for tool in TOOLS}
    dut_versions = {tool: getattr(args, f"dut_{tool}") for tool in TOOLS}

    applied: list[dict] = []
    interactivity_lost: list[dict] = []
    interactivity_restored: list[dict] = []
    examples_changed = False

    for e in examples:
        project = e["project"]
        rst_file = e["rst_file"]
        line = e["line"]
        status = e["status"]
        unpin_entry = by_file_line_unpinned.get((rst_file, line))
        base = {"project": project, "rst_file": rst_file, "line": line}

        # A fix the reviewer did not accept goes away before anything else
        # happens to the block.
        if fix_record(e) is not None and status != "fixed":
            ok, reason = revert_example(e, LEDGER)
            entry = {**base, "action": "fix_reverted", "ok": ok,
                     "note": f"reviewer decided '{status}', not 'fixed'"}
            if reason:
                entry["reason"] = reason
            applied.append(entry)
            examples_changed = True

        if unpin_entry and status in ("pass", "ignored_diff", "fixed"):
            ok, reason, buttons = drop_pin(unpin_entry)
            entry = {**base, "action": "pin_dropped", "ok": ok}
            if buttons:
                entry["buttons_restored"] = [b + "_button" for b in buttons]
                interactivity_restored.append({**base, "buttons": entry["buttons_restored"],
                                               "hidden": bool(e.get("hidden"))})
            elif ok:
                entry["note"] = "no_button kept: no class on the block stands for a button"
            if reason:
                entry["reason"] = reason
            applied.append(entry)
        elif unpin_entry and status == "failed":
            applied.append({**base, "action": "pin_retained", "ok": True})
        elif status == "fixed":
            applied.append({**base, "action": "fix_accepted", "ok": True,
                            "note": "the example's code was changed during review; no pin"})
        elif not unpin_entry and status == "failed":
            versions = tools_to_pin(e, ref_versions)
            ok, buttons_before = add_pin(rst_file, line, project, versions)
            entry = {**base, "action": "pin_added", "versions": versions, "ok": ok}
            if buttons_before:
                entry["buttons_replaced"] = [b + "_button" for b in buttons_before]
                interactivity_lost.append({**base, "buttons": entry["buttons_replaced"],
                                           "hidden": bool(e.get("hidden"))})
            applied.append(entry)

    if args.variable_output_candidates:
        candidates = load_yaml(args.variable_output_candidates,
                               default={"variable_output_candidates": []})
        for c in candidates.get("variable_output_candidates", []):
            if c.get("confirmed") is not True:
                continue  # unconfirmed (None) or explicitly rejected (False): leave alone
            add = c["kind"] == "missing_class"
            ok = set_variable_output_class(c["rst_file"], c["line"], c["project"], add)
            applied.append({"project": c["project"], "rst_file": c["rst_file"], "line": c["line"],
                            "action": "variable_output_class_added" if add
                                      else "variable_output_class_removed",
                            "ok": ok})

    try:
        bump_default_version(args.toolchain_ini, dut_versions)
    except (FileNotFoundError, IsADirectoryError) as e:
        print(f"error: {e}", file=sys.stderr)
        return 1
    applied.append({"action": "default_version_bumped", "versions": dut_versions, "ok": True})

    report["applied"] = {
        "timestamp": utc_now_iso(),
        # Every line number below is the one recorded before this run's
        # edits (the same numbers examples.yaml and the unpin manifest use);
        # the run's line_shifts.yaml says how far each has moved since.
        "line_numbers": "as recorded before this run's edits; see line_shifts.yaml",
        "changes": applied,
        "interactivity_lost": interactivity_lost,
        "interactivity_restored": interactivity_restored,
    }
    atomic_write_yaml(args.report, report)
    if examples_changed:
        atomic_write_yaml(args.examples, examples_data)

    if interactivity_restored:
        hidden_count = sum(1 for item in interactivity_restored if item["hidden"])
        print(f"\n{len(interactivity_restored)} example(s) got their button back because their "
              f"pin was dropped ({len(interactivity_restored) - hidden_count} published, "
              f"{hidden_count} in hidden content):")
        for item in interactivity_restored:
            print(f"  - {item['project']} ({item['rst_file']}:{item['line']}): "
                  f"no_button -> {', '.join(item['buttons'])}"
                  + (" [hidden]" if item["hidden"] else ""))
    fixes = [c for c in applied if c["action"] == "fix_accepted"]
    if fixes:
        print(f"\n{len(fixes)} example(s) were fixed instead of pinned (their code changed "
              f"in content/; see examples.yaml's judgment.fix for each diff):")
        for item in fixes:
            print(f"  - {item['project']} ({item['rst_file']}:{item['line']})")

    failed_changes = [c for c in applied if c.get("ok") is False]
    if interactivity_lost:
        hidden_count = sum(1 for item in interactivity_lost if item["hidden"])
        print(f"\n{len(interactivity_lost)} example(s) lost their button because they had "
              f"to be pinned ({len(interactivity_lost) - hidden_count} published, "
              f"{hidden_count} in hidden content):")
        for item in interactivity_lost:
            print(f"  - {item['project']} ({item['rst_file']}:{item['line']}): "
                  f"{', '.join(item['buttons'])} -> no_button"
                  + (" [hidden]" if item["hidden"] else ""))
    retained = [c for c in applied if c["action"] == "pin_retained"]
    if retained:
        print(f"\n{len(retained)} pinned example(s) still fail under the candidate and keep "
              f"their pin:")
        for item in retained:
            print(f"  - {item['project']} ({item['rst_file']}:{item['line']})")
    print("\n(Line numbers above and in the report are those recorded before this run's "
          "edits; after inserted lines, a block may now sit a few lines further down -- "
          "the run's line_shifts.yaml records every shift.)")
    print(f"\nApplied {len(applied) - len(failed_changes)} change(s)"
          + (f"; {len(failed_changes)} could not be applied (see the warnings above)"
             if failed_changes else "")
          + f". See {args.report} for the full record.")
    return 1 if failed_changes else 0


if __name__ == "__main__":
    raise SystemExit(main())
