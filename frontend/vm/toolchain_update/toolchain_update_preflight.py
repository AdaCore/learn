#! /usr/bin/env python3

"""Check that the VM will really run under the toolchain toolchain.ini names.

Run by ``toolchain_update_run.sh`` before every ``make``. For each tool it
checks three things and refuses to continue if any disagree with
``[default_version]``:

1. ``<default>/<tool>`` (the symlink ``PATH`` falls through to for every
   unpinned block) resolves to ``<root>/<tool>/<version>``.
2. No stale ``<selected>/<tool>`` link is left over from an interrupted
   check -- ``PATH`` lists ``selected`` first, so a leftover one would
   override the default for every block until the first pinned block
   resets it.
3. The tool found on ``PATH`` (``shutil.which``) lives under the expected
   install directory, and its ``--version`` output is captured for the
   record.

The point is to make the failure mode "the DUT run silently used the REF
compiler" impossible to miss: it is cheap to check, and the comparison is
worthless if it is wrong. ``--out`` writes what was found as YAML so the run
directory carries a record of the exact versions each side ran under.

Usage:
    toolchain_update_preflight.py --toolchain-ini INI [--out FILE]
"""

from __future__ import annotations

import argparse
import os
import shutil
import subprocess
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from _common import TOOLS, atomic_write_yaml, ini_versions, read_ini, utc_now_iso  # noqa: E402

# The executable to look up on PATH for each toolchain directory.
EXECUTABLES = {"gnat": "gnat", "gnatprove": "gnatprove", "gprbuild": "gprbuild"}


def version_output(executable: str) -> str | None:
    try:
        result = subprocess.run([executable, "--version"], capture_output=True,
                                text=True, timeout=30, check=False)
    except (FileNotFoundError, subprocess.TimeoutExpired):
        return None
    return (result.stdout or result.stderr).strip().splitlines()[0] if (result.stdout or result.stderr) else ""


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--toolchain-ini", required=True)
    parser.add_argument("--out", help="Write the findings as YAML here")
    args = parser.parse_args()

    config = read_ini(args.toolchain_ini)
    root = config["toolchain_path"]["root"].strip()
    default_dir = config["toolchain_path"]["default"].strip()
    selected_dir = config["toolchain_path"]["selected"].strip()
    expected = ini_versions(config, "default_version")

    problems: list[str] = []
    record: dict[str, dict] = {}

    for tool in TOOLS:
        version = expected[tool]
        install_dir = os.path.realpath(os.path.join(root, tool, version))
        link = os.path.join(default_dir, tool)
        link_target = os.path.realpath(link) if os.path.lexists(link) else None
        stale = os.path.join(selected_dir, tool)
        stale_target = os.path.realpath(stale) if os.path.lexists(stale) else None
        found = shutil.which(EXECUTABLES[tool])
        found_real = os.path.realpath(found) if found else None
        version_line = version_output(found) if found else None

        record[tool] = {
            "expected_version": version,
            "install_dir": install_dir,
            "default_link": link,
            "default_link_target": link_target,
            "stale_selected_link_target": stale_target,
            "on_path": found_real,
            "version_output": version_line,
        }

        if not os.path.isdir(install_dir):
            problems.append(f"{tool}: {install_dir} is not installed")
        if link_target != install_dir:
            problems.append(f"{tool}: {link} -> {link_target}, expected {install_dir}")
        if stale_target is not None:
            problems.append(f"{tool}: stale {stale} -> {stale_target} would override the default")
        if found_real is None:
            problems.append(f"{tool}: '{EXECUTABLES[tool]}' not found on PATH")
        elif not found_real.startswith(install_dir + os.sep):
            problems.append(f"{tool}: PATH resolves to {found_real}, not under {install_dir}")

        print(f"{tool:<10} expected {version:<12} default -> {link_target}   "
              f"on PATH: {found_real}   [{version_line or 'no --version output'}]")

    if args.out:
        atomic_write_yaml(args.out, {"checked": utc_now_iso(), "toolchain_ini": os.path.abspath(args.toolchain_ini),
                                     "ok": not problems, "problems": problems, "tools": record})

    if problems:
        print("\nerror: the toolchain this VM would run under does not match toolchain.ini:",
              file=sys.stderr)
        for p in problems:
            print(f"  - {p}", file=sys.stderr)
        print("\nFix with toolchain_update_set_default.py (re-points the default links) "
              "and/or vm_cache_gnat_install.sh, then re-run.", file=sys.stderr)
        return 1
    print("preflight ok")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
