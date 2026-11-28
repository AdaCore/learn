#! /usr/bin/env python3

"""Temporarily remove toolchain pins from code blocks.

Record each original directive and its block checksum in a manifest.
This lets the restore script put the pins back without discarding
unrelated edits.
"""

from __future__ import annotations

import argparse
import glob
import os
import re
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from _common import (  # noqa: E402
    atomic_write_yaml, find_directive_index, load_yaml, normalize_path, sha256_text,
    utc_now_iso,
)

from rst_code_example_pipeline import blocks as rst_blocks  # noqa: E402

PIN_PATTERNS = {
    "gnat": re.compile(r"\s+gnat=\S+"),
    "gnatprove": re.compile(r"\s+gnatprove=\S+"),
    "gprbuild": re.compile(r"\s+gprbuild=\S+"),
}


def find_rst_files(content_dir: str) -> list[str]:
    # Normalize paths to match the block metadata, even for relative inputs.
    return sorted(
        normalize_path(p)
        for p in glob.glob(os.path.join(content_dir, "**", "*.rst"), recursive=True)
    )


def strip_pins_from_line(line: str) -> tuple[str, list[str]]:
    """Remove any ``tool=version`` pin tokens from one directive line.

    Returns the modified line and the list of tool names that were pinned
    on it (empty if the line had no pin at all).
    """
    removed: list[str] = []
    new_line = line
    for tool, pattern in PIN_PATTERNS.items():
        if pattern.search(new_line):
            removed.append(tool)
            new_line = pattern.sub("", new_line)
    return new_line, removed


def unpin_file(rst_file: str) -> list[dict]:
    """Strip every pin in one file, rewriting it in place if anything changed.

    Returns one manifest entry per modified ``.. code::`` line.
    """
    with open(rst_file, "r", encoding="utf-8") as f:
        original_text = f.read()
    lines = original_text.splitlines(keepends=True)

    code_blocks = [
        b for b in rst_blocks.Block.get_blocks_from_rst(rst_file, original_text)
        if isinstance(b, rst_blocks.CodeBlock)
    ]

    entries: list[dict] = []
    changed = False

    for block in code_blocks:
        pinned_tools = [
            tool for tool, version in (
                ("gnat", block.gnat_version),
                ("gnatprove", block.gnatprove_version),
                ("gprbuild", block.gprbuild_version),
            )
            if version[0] == "selected"
        ]
        if not pinned_tools:
            continue

        directive_index = find_directive_index(lines, block.line_start)
        original_line = lines[directive_index]
        new_line, removed = strip_pins_from_line(original_line)
        if not removed:
            # Should not happen if pinned_tools is non-empty, but don't
            # silently corrupt the file if the two disagree.
            continue

        lines[directive_index] = new_line
        changed = True

        entries.append({
            "file": rst_file,
            "line": directive_index + 1,  # 1-based, for human/editor reference
            "original_line": original_line.rstrip("\n"),
            "unpinned_line": new_line.rstrip("\n"),
            "removed_pins": {tool: getattr(block, f"{tool}_version")[1] for tool in removed},
            "project": block.project,
            "block_checksum": sha256_text(block.text),
            "timestamp": utc_now_iso(),
        })

    if changed:
        with open(rst_file, "w", encoding="utf-8") as f:
            f.writelines(lines)

    return entries


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--content-dir", default="content",
                         help="Root of the content tree to scan (default: content)")
    parser.add_argument("--manifest", required=True,
                         help="Path to write the unpin manifest YAML to")
    args = parser.parse_args()

    manifest = load_yaml(args.manifest, default={"unpinned": []})
    all_entries = list(manifest.get("unpinned", []))

    total_files = 0
    for rst_file in find_rst_files(args.content_dir):
        entries = unpin_file(rst_file)
        if entries:
            total_files += 1
            all_entries.extend(entries)
            # Flush after every file, not once at the end -- see _common.py.
            atomic_write_yaml(args.manifest, {"unpinned": all_entries})
            for e in entries:
                print(f"unpinned {e['project'] or e['file']}:{e['line']} "
                      f"({', '.join(e['removed_pins'])})")

    atomic_write_yaml(args.manifest, {"unpinned": all_entries})
    print(f"Unpinned {len(all_entries)} code block(s) across {total_files} file(s).")
    print(f"Manifest: {args.manifest}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
