#! /usr/bin/env python3

"""Make a reviewed toolchain-update decision permanent.

Only runs anything when ``report.yaml`` says ``decision: proceed`` *and*
nothing is still pending review (including examples parked as
``needs_investigation``). A failed update (``decision: abort``) makes this
script a deliberate no-op, so that aborting a toolchain update never
leaves any trace in `content/` or `toolchain.ini`, as required. A pending
example is an error: acting on a compare-time ``failed`` that nobody has
looked at would pin an example on no evidence.

What "proceed" actually applies, per example, driven by the *final* status
in ``examples.yaml`` (after human review has resolved every escalation) and
the record of what ``toolchain_update_unpin.py`` temporarily removed:

- An example that was previously pinned and now **passes** unpinned under
  the DUT default: the pin is no longer needed. Its pin is removed for
  real -- not reverted, actually dropped, since
  ``toolchain_update_restore.py`` already put the original pinned line
  back provisionally after the DUT run. The block's body is re-hashed and
  compared with the unpin manifest first: if the code changed during the
  run, the comparison doesn't describe this block and the pin stays.
- An example that was previously pinned and still **fails** unpinned: its
  original pin is already back in place (restore.py did that); nothing
  further to do for it here.
- An example that was **not** previously pinned but now fails under the
  DUT default: a new pin is added, for every tool whose version differed
  between the two runs (``ref_toolchain``/``dut_toolchain`` in
  examples.yaml), to the version the REF side actually ran under. The
  checker only allows a pin on a ``no_button`` block, so any
  ``*_button`` on the directive is replaced with ``no_button``, and the
  class the pipeline treats as that button's equivalent (``ada-run`` for
  ``run_button``, and so on) is added so the block keeps being checked --
  the example stops being interactive on the published page, but not
  being tested. That is a real, reader-visible cost, so every such block is
  listed under ``applied.interactivity_lost`` in ``report.yaml`` (with a
  ``hidden`` flag) and printed at the end.
- The reverse holds when a pin is dropped: the website's backend only runs
  the default toolchain, so a pinned block was given ``no_button`` *only*
  because its toolchain could not be offered to the reader. Once the pin
  goes, the block's equivalent classes are turned back into the buttons
  they stand for (``ada-run`` -> ``run_button``, and so on; the same table
  read the other way), those classes are removed again, and the block is
  listed under ``applied.interactivity_restored``. A pin and its removal
  therefore round-trip a block exactly.
- An example whose reviewer decision is ``fixed`` (its code was changed
  during review so it works with the candidate, see
  ``toolchain_update_fix.py``) needs no pin; the change is already in
  ``content/``. If it was pinned before, that pin is dropped like any other
  pin an example no longer needs. A recorded fix whose example was decided
  anything *other* than ``fixed`` is reverted here first, so the reviewer's
  decision, not the first-pass attempt, is what ends up in ``content/``.
- Every line number acted on here was recorded before any edit, and adding
  a ``:class:`` line (or a fix that changes the number of lines) moves every
  later line of that file; the run's edit ledger (``_common.EditLedger``,
  shared with the fix script) keeps later edits in the same file on target.
- ``[default_version]`` in ``toolchain.ini`` is bumped to the DUT versions,
  for real this time, together with the VM's default symlinks (see
  ``_common.set_default_versions``), and the DUT versions are added to
  ``[toolchains]`` if missing.

Every action here targets a block by its own ``(rst_file, line)`` --
``examples.yaml`` and ``unpin_manifest.yaml`` both key on the actual
``.. code::`` directive line, read the same way (see
``_common.find_directive_index``) -- rather than searching ``content/`` for
"the" block matching a project name. A project name is not a reliable
search key here: the same project can legitimately be built from several
``.. code::`` blocks (a declaration shown in one, a client using it in a
later one), each checked independently, so "the first block with this
project name" is not necessarily the one a given example record describes.

Every change this script makes is also recorded back into ``report.yaml``
under ``applied``, so the run's own report states exactly what was changed
and why -- not just what was decided.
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

# A button does two things: it puts a widget on the published page, and it
# tells the checker what to do with the block (build it, run it, prove it).
# The checker only allows ``no_button`` on a pinned block, and ``no_button``
# asks for nothing -- so replacing a button with it silently turns the check
# off unless the class that asks for the same check is added at the same
# time. These are the classes the pipeline treats as equivalent to each
# button (``blocks.py``'s run_it/compile_it/prove_it), and the way every
# pinned block already in content/ is written (``no_button`` + ``:class:
# ada-run``, for instance).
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
    """The indentation of the block's own content, which a new ``:class:``
    line has to share.

    An option line indented deeper than the body is not an option to
    docutils: it becomes part of the directive's arguments and the block
    fails to parse ("maximum 1 argument(s) allowed, 3 supplied"). The
    directive's indent plus a fixed four is therefore not safe -- a block
    whose body is indented by three (they exist) breaks. The body is the
    first non-blank line after the directive that isn't itself an option.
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
    """Add a version pin to the directive at ``rst_file:line_no``.

    ``line_no`` is already the directive line (examples.yaml records it the
    same way unpin_manifest.yaml does -- see compare.py's ``directive_line``)
    -- no searching for it by project name, which would be ambiguous
    whenever a project is built from more than one ``.. code::`` block.

    Returns whether the pin was written and which buttons had to be
    replaced with ``no_button`` to make the pin legal for the checker. Each
    replaced button's check is kept alive through its equivalent class (see
    ``BUTTON_EQUIVALENT_CLASS``); without that, the pinned block would never
    be built, run or proved again, and a pin nobody checks is worthless.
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
    """Add or remove the ada-run-expect-variable-output class on a block.

    A block's :class: line (if any) sits on the line immediately after its
    .. code:: directive -- see Block.get_blocks_from_rst's own handling of
    `classes_re`. ``line_no`` is that directive's own line as recorded
    before this script ran (adjusted here for lines inserted above it) --
    see ``add_pin`` for why this doesn't search by project name.
    """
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
    """Which tools to pin for a newly failing block, and to which version.

    Every tool whose version differed between the REF and DUT runs of this
    block, pinned to what REF actually ran under. If the example doesn't
    carry that information (an examples.yaml from an older compare), pin
    all three to the REF defaults rather than guess from the stage name.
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
                        help="variable_output_candidates.yaml from "
                             "toolchain_update_lint_variable_output.py, after a human "
                             "has set 'confirmed: true' or 'confirmed: false' on each "
                             "entry worth acting on")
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
        print(f"error: {len(pending)} example(s) are still pending review (undecided or "
              f"'needs investigation'). Decide them with a review tool, run "
              f"toolchain_update_recompute_report.py, and only then apply:", file=sys.stderr)
        for e in pending:
            print(f"  - {example_label(e)}", file=sys.stderr)
        return 1

    manifest = load_yaml(args.unpin_manifest, default={"unpinned": []})["unpinned"]
    # Keyed by (file, line) -- both files are normalized (_common.normalize_path)
    # and record the .. code:: directive's own line the same way (see
    # compare.py's directive_line / unpin.py's find_directive_index), so the
    # two agree on identity for the same block even when a project is built
    # from more than one .. code:: block.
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
