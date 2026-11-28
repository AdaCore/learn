#! /usr/bin/env python3

"""Set the default toolchain versions in ``toolchain.ini`` and the VM links.

Update both so the tools found on PATH match the configured versions.
"""

from __future__ import annotations

import argparse
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from _common import TOOLS, set_default_versions  # noqa: E402


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--toolchain-ini", required=True)
    for tool in TOOLS:
        parser.add_argument(f"--{tool}", required=True, help=f"{tool} version to make the default")
    args = parser.parse_args()

    versions = {tool: getattr(args, tool) for tool in TOOLS}
    try:
        set_default_versions(args.toolchain_ini, versions)
    except (FileNotFoundError, IsADirectoryError) as e:
        print(f"error: {e}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
