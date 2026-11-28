#! /usr/bin/env python3

"""Restore the pins and defaults that were temporarily changed for DUT.

Restore a directive only if it still matches the unpin manifest. Report
skipped directives and warn if a block's body changed. Restore the REF
versions in ``toolchain.ini`` and the VM's default links.
"""

from __future__ import annotations

import argparse
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from _common import TOOLS, block_checksum_at, load_yaml, set_default_versions  # noqa: E402


def restore_pins(manifest_path: str) -> tuple[int, int]:
    manifest = load_yaml(manifest_path, default={"unpinned": []})
    entries = manifest.get("unpinned", [])

    restored = 0
    skipped = 0

    # Group by file so each file is read and written at most once.
    by_file: dict[str, list[dict]] = {}
    for entry in entries:
        by_file.setdefault(entry["file"], []).append(entry)

    for rst_file, file_entries in by_file.items():
        if not os.path.isfile(rst_file):
            print(f"error: {rst_file} no longer exists; cannot restore "
                  f"{len(file_entries)} entr{'y' if len(file_entries) == 1 else 'ies'}")
            skipped += len(file_entries)
            continue

        with open(rst_file, "r", encoding="utf-8") as f:
            lines = f.readlines()

        changed = False
        for entry in sorted(file_entries, key=lambda e: e["line"]):
            idx = entry["line"] - 1
            if idx >= len(lines):
                print(f"error: {rst_file}:{entry['line']} no longer exists in the file")
                skipped += 1
                continue

            current = lines[idx].rstrip("\n")
            expected = entry["unpinned_line"]
            if current != expected:
                print(f"warning: {rst_file}:{entry['line']} does not match the "
                      f"unpinned text this process wrote -- leaving it alone.\n"
                      f"  expected: {expected}\n"
                      f"  found:    {current}")
                skipped += 1
                continue

            recorded = entry.get("block_checksum")
            if recorded:
                try:
                    current_checksum = block_checksum_at(rst_file, entry["line"])
                except Exception as e:  # parser trouble must not block a restore
                    current_checksum = None
                    print(f"warning: couldn't re-parse {rst_file} to verify the block checksum ({e})")
                if current_checksum is not None and current_checksum != recorded:
                    print(f"warning: {rst_file}:{entry['line']}: the block's body changed "
                          f"since it was unpinned (checksum differs). Restoring the pin "
                          f"anyway, but the comparison for this block may not describe "
                          f"the code that is there now.")

            lines[idx] = entry["original_line"] + "\n"
            changed = True
            restored += 1

        if changed:
            with open(rst_file, "w", encoding="utf-8") as f:
                f.writelines(lines)

    return restored, skipped


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--manifest", required=True,
                        help="Path to the YAML manifest of removed pins")
    parser.add_argument("--toolchain-ini",
                        help="Path to toolchain.ini to restore [default_version] in "
                             "(omit to skip -- e.g. when only pins need restoring)")
    parser.add_argument("--ref-gnat", help="REF gnat version to restore")
    parser.add_argument("--ref-gnatprove", help="REF gnatprove version to restore")
    parser.add_argument("--ref-gprbuild", help="REF gprbuild version to restore")
    args = parser.parse_args()

    restored, skipped = restore_pins(args.manifest)
    print(f"Restored {restored} code block(s); skipped {skipped}"
          + (" (see warnings above)." if skipped else "."))

    if args.toolchain_ini:
        ref_versions = {
            tool: version for tool, version in (
                (tool, getattr(args, f"ref_{tool}")) for tool in TOOLS
            )
            if version
        }
        if not ref_versions:
            print("error: --toolchain-ini given but no --ref-* version provided", file=sys.stderr)
            return 1
        try:
            set_default_versions(args.toolchain_ini, ref_versions)
        except (FileNotFoundError, IsADirectoryError) as e:
            print(f"error: {e}", file=sys.stderr)
            return 1

    return 1 if skipped else 0


if __name__ == "__main__":
    raise SystemExit(main())
