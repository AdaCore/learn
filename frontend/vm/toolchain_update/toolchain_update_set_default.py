#! /usr/bin/env python3

"""Switch ``[default_version]`` in toolchain.ini *and* the VM's default symlinks.

This is RUNBOOK.md's step 3, the provisional switch to the candidate (DUT)
toolchain before the DUT run. It exists as its own script, rather than
three ``crudini --set`` lines, because editing ``toolchain.ini`` is only
half of what "switch the default" means on the VM:

- The Python side (``rst_code_example_pipeline``) reads the default version
  from ``toolchain.ini`` and uses it to label a block's ``block_info.json``.
- The compiler an unpinned block actually runs under is found through
  ``PATH``, which goes through the ``<default>/<tool>`` symlinks the
  Vagrantfile created at provisioning time from the ``[default_version]``
  of that moment. ``toolchain_setup.set_toolchain`` only creates
  ``<selected>/<tool>`` links for *pinned* blocks; for a default block it
  does nothing, and ``PATH`` falls through to ``<default>/<tool>/bin``.

Changing only the ``.ini`` therefore produces a DUT run that compiles
everything with the REF toolchain and reports it as the candidate's output.
``_common.set_default_versions`` does both halves, and every step that
changes the default (this one, restore, apply) goes through it.

The edit keeps the file's formatting: only the three values change.

Usage:
    toolchain_update_set_default.py --toolchain-ini INI \\
        --gnat VER --gnatprove VER --gprbuild VER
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
