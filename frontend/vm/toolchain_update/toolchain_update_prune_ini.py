#! /usr/bin/env python3

"""Drop toolchain versions from `[toolchains]` that no content pin needs.

Run after `toolchain_update_apply.py`, once pins have been added, dropped,
and `[default_version]` bumped for real. A version stays in `[toolchains]`
only if it is the current default, or at least one `.. code::` line in
`content/` still pins it. Everything else is a version that was only ever
installed for examples that no longer need it -- the long-term goal stated
alongside this whole process is to need as few GNAT toolchains as possible,
and this is the step that actually shrinks the list rather than only ever
growing it.

This only edits `toolchain.ini` (in place, keeping its formatting); it does
not remove anything from disk -- that is `toolchain_update_vm_cleanup.sh`'s
job, run afterward, driven by whatever this script leaves out of
`[toolchains]`.
"""

from __future__ import annotations

import argparse
import glob
import os
import re
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from _common import TOOLS, atomic_write_yaml, ini_toolchain_list, read_ini, set_ini_values  # noqa: E402

PIN_PATTERNS = {
    tool: re.compile(rf"\b{tool}=(\S+)") for tool in TOOLS
}


def referenced_versions(content_dir: str) -> dict[str, set[str]]:
    referenced: dict[str, set[str]] = {tool: set() for tool in PIN_PATTERNS}
    for rst_file in glob.glob(os.path.join(content_dir, "**", "*.rst"), recursive=True):
        with open(rst_file, "r", encoding="utf-8", errors="replace") as f:
            for line in f:
                if not line.lstrip().startswith(".. code::"):
                    continue
                for tool, pattern in PIN_PATTERNS.items():
                    m = pattern.search(line)
                    if m:
                        referenced[tool].add(m.group(1))
    return referenced


def prune(toolchain_ini: str, content_dir: str, report_path: str | None) -> dict:
    config = read_ini(toolchain_ini)
    referenced = referenced_versions(content_dir)

    removed: dict[str, list[str]] = {}
    kept: dict[str, list[str]] = {}
    new_values: dict[str, str] = {}

    for tool in TOOLS:
        default_version = config["default_version"][tool].strip()
        versions = ini_toolchain_list(config, tool)
        keep = [v for v in versions if v == default_version or v in referenced[tool]]
        drop = [v for v in versions if v not in keep]
        kept[tool] = keep
        removed[tool] = drop
        new_values[tool] = "  ".join(keep)

    set_ini_values(toolchain_ini, "toolchains", new_values)

    result = {"kept": kept, "removed": removed}
    if report_path:
        atomic_write_yaml(report_path, {"toolchains_prunable": result})
    return result


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--toolchain-ini", required=True)
    parser.add_argument("--content-dir", default="content")
    parser.add_argument("--report", help="Optional path to also write the result as YAML")
    args = parser.parse_args()

    result = prune(args.toolchain_ini, args.content_dir, args.report)

    any_removed = any(result["removed"].values())
    for tool, versions in result["removed"].items():
        if versions:
            print(f"{tool}: removed {', '.join(versions)} (no longer referenced)")
    if not any_removed:
        print("Nothing to prune -- every installed version is still referenced.")
    print(f"\nRemaining in [toolchains]: {result['kept']}")
    if any_removed:
        print("\nRun toolchain_update_vm_cleanup.sh next to remove the unused "
              "installs from /opt/ada.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
