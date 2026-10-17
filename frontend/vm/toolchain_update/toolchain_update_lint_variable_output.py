#! /usr/bin/env python3

"""Lint for the ``ada-run-expect-variable-output`` class, in both directions.

A random numeric value and a correct deterministic one are textually
indistinguishable -- both are just digits in a `Put_Line` line. So this
script never tries to infer *from the output* that an example's result is
expected to vary; instead it looks at the *source*, for the handful of
constructs known to produce output that changes from one run to the next:

- ``'Image`` applied to an access object or access type (a raw pointer
  prints as ``(access 7fff64b23988)``, see
  content/courses/whats-new-in-ada-2022/chapters/image_attribute.rst)
- ``'Address`` being printed (``System.Address_Image``, ``To_Integer`` of
  an address, or ``'Address`` on a ``Put``/``'Image`` line)
- ``Ada.Numerics.Float_Random`` / ``Discrete_Random`` (see
  content/courses/intro-to-ada/chapters/standard_library_numerics.rst)
- a ``Clock`` read from ``Ada.Calendar`` / ``Ada.Real_Time``
- ``Ada.Task_Identification`` image of a task
- output written from more than one task at once (two task bodies that
  print, or a task body and the main program both printing; also a task
  *type* whose body prints, since such a type exists to be instantiated
  more than once) -- see
  content/courses/Ada_For_The_Embedded_C_Developer/chapters/03_Concurrency.rst,
  whose prose itself says the output "may be interspersed"

A block is judged on the text of every block of the same project that
precedes it in the file, plus its own: blocks that share a ``project=`` are
built as one program, so a procedure that prints an address in the first
block makes every later block of that project that calls it print one too.

The rules look at what is *printed* (or at least at which objects are
declared as access values), not at whether a word occurs anywhere in the
block: a first version flagged every block that merely declared an access
type and printed an integer, which is most of the access-types chapters,
and a lint that is wrong nine times in ten gets ignored.

A match here is still a *candidate*, not a verdict -- this heuristic can
only say "this block probably needs a closer look," never "this is fine to
ignore." Deciding what's actually safe to ignore in a given diff happens
fresh, at review time, for every toolchain update -- the AI verdict step
(toolchain_update_compare.py's docstring) renders that judgment each time
rather than consulting anything stored here. The class itself is not
interpreted by the pipeline; compare.py records it per example and the
review tools show it, so a reviewer knows a run-stage difference was
expected by the content author.

Run this any time, independent of an actual toolchain update -- it is a
recurring lint, meant to catch new content that should carry the class but
doesn't yet, as well as a class that no longer has anything backing it up
(the construct it was presumably added for is no longer there, or never
matched in the first place).
"""

from __future__ import annotations

import argparse
import glob
import os
import re
import sys
from dataclasses import dataclass, field

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from _common import VARIABLE_OUTPUT_CLASS, atomic_write_yaml, find_directive_index, normalize_path  # noqa: E402

from rst_code_example_pipeline import blocks as rst_blocks  # noqa: E402

IDENT = r"[A-Za-z]\w*"
ACCESS_TYPE_DECL_RE = re.compile(
    rf"\btype\s+({IDENT})\s+is\s+(?:not\s+null\s+)?access\b", re.IGNORECASE)
ACCESS_OBJECT_DECL_RE = re.compile(
    rf"\b({IDENT}(?:\s*,\s*{IDENT})*)\s*:\s*(?:aliased\s+)?(?:constant\s+)?(?:not\s+null\s+)?access\b",
    re.IGNORECASE)
OBJECT_DECL_RE = re.compile(
    rf"\b({IDENT}(?:\s*,\s*{IDENT})*)\s*:\s*(?:aliased\s+)?(?:constant\s+)?(?:not\s+null\s+)?({IDENT})\b",
    re.IGNORECASE)
OUTPUT_LINE_RE = re.compile(r"\bPut(?:_Line)?\b|'Image\b|'Img\b", re.IGNORECASE)


def access_image_printed(text: str) -> bool:
    """``X'Image`` where X is an access object, or ``T'Image (...)`` for an access type T."""
    access_types = {m.group(1).lower() for m in ACCESS_TYPE_DECL_RE.finditer(text)}
    access_objects: set[str] = set()
    for m in ACCESS_OBJECT_DECL_RE.finditer(text):
        access_objects.update(n.strip().lower() for n in m.group(1).split(","))
    for m in OBJECT_DECL_RE.finditer(text):
        if m.group(2).lower() in access_types:
            access_objects.update(n.strip().lower() for n in m.group(1).split(","))
    for m in re.finditer(rf"\b({IDENT})'(?:Image|Img)\b", text, re.IGNORECASE):
        if m.group(1).lower() in access_objects | access_types:
            return True
    return False


def address_printed(text: str) -> bool:
    if re.search(r"\bAddress_Image\b", text):
        return True
    if re.search(r"\bTo_Integer\s*\([^)]*'Address", text, re.IGNORECASE):
        return True
    return any("'Address" in line and OUTPUT_LINE_RE.search(line)
               for line in text.splitlines())


def clock_read(text: str) -> bool:
    withs = re.search(r"\bwith\s+Ada\.(Calendar|Real_Time)\b", text) is not None
    return withs and re.search(r"\bClock\b", text) is not None


def task_id_printed(text: str) -> bool:
    return (re.search(r"\bAda\.Task_Identification\b", text) is not None
            and re.search(r"\bImage\b", text) is not None)


TASK_BODY_RE = re.compile(r"^\s*task\s+body\s+(\w+)\s+is\b", re.IGNORECASE | re.MULTILINE)


def task_output_interleaved(text: str) -> bool:
    """More than one thread of control prints, so line order can vary.

    Each ``task body X is ... end X;`` is cut out of the text; a body that
    contains a ``Put``/``'Image`` counts as a printing task, and whatever
    remains outside every task body (the main program, ordinary
    subprograms) counts as one more printing context if it prints too.
    Interleaving is possible when two task bodies print, when a task body
    and the remainder both print, or when the printing task body belongs to
    a ``task type`` (declared to be instantiated more than once).
    """
    printing_task = 0
    remainder = text
    for m in list(TASK_BODY_RE.finditer(text))[::-1]:
        end_re = re.compile(rf"^\s*end\s+{re.escape(m.group(1))}\s*;", re.IGNORECASE | re.MULTILINE)
        end_m = end_re.search(text, m.end())
        body_end = end_m.end() if end_m else len(text)
        if OUTPUT_LINE_RE.search(text[m.start():body_end]):
            printing_task += 1
        remainder = remainder[:m.start()] + remainder[body_end:]
    if printing_task == 0:
        return False
    printing_other = OUTPUT_LINE_RE.search(remainder) is not None
    has_task_type = re.search(r"\btask\s+type\b", text, re.IGNORECASE) is not None
    return printing_task >= 2 or printing_other or has_task_type


# Each heuristic is (label, predicate over the block's text).
CONSTRUCTS = [
    ("'Image of an access object or type", access_image_printed),
    ("'Address printed", address_printed),
    ("Ada.Numerics random generator",
     lambda t: re.search(r"Ada\.Numerics\.(Float_Random|Discrete_Random)\b", t) is not None),
    ("Ada.Calendar / Ada.Real_Time clock read", clock_read),
    ("Ada.Task_Identification image", task_id_printed),
    ("output from more than one task (interleaving)", task_output_interleaved),
]


@dataclass
class Finding:
    project: str | None
    rst_file: str
    line: int  # the .. code:: directive's own line -- see _common.find_directive_index
    kind: str  # "missing_class" | "stale_class"
    constructs: list[str] = field(default_factory=list)


def find_rst_files(content_dir: str) -> list[str]:
    # Normalized so a confirmed candidate's rst_file matches what
    # toolchain_update_apply.py (and examples.yaml) use for the same file --
    # see _common.normalize_path.
    return sorted(
        normalize_path(p)
        for p in glob.glob(os.path.join(content_dir, "**", "*.rst"), recursive=True)
    )


def matching_constructs(text: str) -> list[str]:
    return [label for label, predicate in CONSTRUCTS if predicate(text)]


def lint_file(rst_file: str) -> list[Finding]:
    with open(rst_file, "r", encoding="utf-8") as f:
        source = f.read()
    lines = source.splitlines(keepends=True)

    findings: list[Finding] = []
    # Every block of a project seen so far, in order: the text a block is
    # judged on is its project's accumulated source, not its own alone.
    project_texts: dict[str | None, list[str]] = {}
    for block in rst_blocks.Block.get_blocks_from_rst(rst_file, source):
        if not isinstance(block, rst_blocks.CodeBlock):
            continue
        if block.language != "ada":
            continue
        project_texts.setdefault(block.project, []).append(block.text)
        if not block.run_it:
            continue  # the lint is about *runtime* output, so only ada-run examples qualify

        constructs = matching_constructs("\n".join(project_texts[block.project]))
        has_class = VARIABLE_OUTPUT_CLASS in block.classes
        if not constructs and not has_class:
            continue

        line = find_directive_index(lines, block.line_start) + 1
        if constructs and not has_class:
            findings.append(Finding(block.project, rst_file, line, "missing_class", constructs))
        elif has_class and not constructs:
            findings.append(Finding(block.project, rst_file, line, "stale_class", []))

    return findings


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--content-dir", default="content")
    parser.add_argument("--out", help="Optional path to also write findings as YAML")
    args = parser.parse_args()

    all_findings: list[Finding] = []
    for rst_file in find_rst_files(args.content_dir):
        all_findings.extend(lint_file(rst_file))

    missing = [f for f in all_findings if f.kind == "missing_class"]
    stale = [f for f in all_findings if f.kind == "stale_class"]

    if missing:
        print(f"{len(missing)} block(s) look like they need "
              f"`:class: {VARIABLE_OUTPUT_CLASS}` but don't have it:")
        for f in missing:
            print(f"  {f.rst_file}:{f.line} ({f.project}) -- {', '.join(f.constructs)}")
    if stale:
        print(f"\n{len(stale)} block(s) carry `:class: {VARIABLE_OUTPUT_CLASS}` "
              f"but no supporting construct was found -- worth a second look:")
        for f in stale:
            print(f"  {f.rst_file}:{f.line} ({f.project})")
    if not missing and not stale:
        print("No findings.")

    if args.out:
        atomic_write_yaml(args.out, {
            "variable_output_candidates": [
                {
                    "project": f.project,
                    "rst_file": f.rst_file,
                    "line": f.line,
                    "kind": f.kind,
                    "constructs": f.constructs,
                    "confirmed": None,
                }
                for f in all_findings
            ],
        })
        print(f"\nWrote {args.out}")

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
