#! /usr/bin/env python3

"""List available GNAT-FSF-builds releases and propose a candidate version.

Queries the same GitHub releases this project already installs from
(`alire-project/GNAT-FSF-builds`), walks every page of them, filters out
drafts, pre-releases, release candidates, snapshots, and anything not built
for `x86_64-linux`, and prints the current default (from `toolchain.ini`)
next to the latest stable release for each tool. This is what backs
RUNBOOK.md's step 0 -- the candidate version is proposed here, not picked
from scratch by whoever is running the update.

Versions already listed in `toolchain.ini`'s `[toolchains]` are marked, so
a candidate that is already installed (because some example pins it) is
recognizable as such.

Usage:
    toolchain_update_check_versions.py [--toolchain-ini PATH]

Requires network access (queries api.github.com, unauthenticated: 60
requests per hour, of which this uses one per 100 releases).
"""

from __future__ import annotations

import argparse
import json
import os
import re
import sys
import urllib.request

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from _common import TOOLS, ini_toolchain_list, read_ini  # noqa: E402

RELEASES_URL = "https://api.github.com/repos/alire-project/GNAT-FSF-builds/releases"
PER_PAGE = 100

# Tags look like "gnat-16.1.0-1", "gnatprove-16.1.0-1", "gprbuild-26.0.0-1".
# These are excluded outright, not just deprioritized -- they are not
# candidates for the published default under any circumstance.
EXCLUDE_RE = re.compile(r"-rc\d*$|-snapshot$|-pre\d*$|-macos", re.IGNORECASE)
LINUX_ASSET_RE = re.compile(r"-x86_64-linux-")


def version_key(version: str) -> list[int | str]:
    """Best-effort numeric sort key: split on digit runs, compare numerically."""
    return [int(p) if p.isdigit() else p for p in re.split(r"(\d+)", version)]


def fetch_releases() -> list[dict]:
    releases: list[dict] = []
    page = 1
    while True:
        request = urllib.request.Request(
            f"{RELEASES_URL}?per_page={PER_PAGE}&page={page}",
            headers={"Accept": "application/vnd.github+json"},
        )
        with urllib.request.urlopen(request, timeout=30) as response:
            batch = json.load(response)
        releases.extend(batch)
        if len(batch) < PER_PAGE:
            return releases
        page += 1


def available_versions(releases: list[dict]) -> dict[str, list[str]]:
    by_tool: dict[str, list[str]] = {tool: [] for tool in TOOLS}
    for release in releases:
        if release.get("draft") or release.get("prerelease"):
            continue
        tag = release["tag_name"]
        for tool in TOOLS:
            prefix = tool + "-"
            if tag.startswith(prefix):
                version = tag[len(prefix):]
                has_linux_asset = any(
                    LINUX_ASSET_RE.search(a.get("name", "")) for a in release.get("assets", []))
                if not EXCLUDE_RE.search(version) and has_linux_asset:
                    by_tool[tool].append(version)
                break
    for tool in by_tool:
        by_tool[tool] = sorted(set(by_tool[tool]), key=version_key)
    return by_tool


def default_toolchain_ini() -> str:
    here = os.path.dirname(os.path.abspath(__file__))
    return os.path.join(
        here, "..", "..", "python", "rst_code_example_pipeline", "src",
        "rst_code_example_pipeline", "data", "toolchain.ini",
    )


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--toolchain-ini", default=default_toolchain_ini())
    args = parser.parse_args()

    config = read_ini(args.toolchain_ini)

    releases = fetch_releases()
    by_tool = available_versions(releases)

    print(f"{'tool':<10} {'current default':<20} {'latest stable available'}")
    for tool in TOOLS:
        current = config["default_version"][tool].strip()
        listed = ini_toolchain_list(config, tool)
        latest = by_tool[tool][-1] if by_tool[tool] else None
        if latest is None:
            marker = "  (no stable release found)"
        elif latest == current:
            marker = "  <- already current"
        elif latest in listed:
            marker = "  <- candidate (already in [toolchains], so already installed)"
        else:
            marker = "  <- candidate"
        print(f"{tool:<10} {current:<20} {(latest or '?'):<25}{marker}")

    print("\nAll non-excluded releases found, oldest to newest ('*' = listed in [toolchains]):")
    for tool in TOOLS:
        listed = set(ini_toolchain_list(config, tool))
        shown = [v + ("*" if v in listed else "") for v in by_tool[tool]]
        print(f"  {tool}: {', '.join(shown) or '(none found)'}")

    print(
        "\nProposal: use the 'latest stable available' column above for each "
        "tool, unless there is a specific reason to target a different "
        "version. Confirm this with whoever asked for the update, then finish "
        "RUNBOOK.md's step 0 (record REF and DUT, create the run directory, "
        "install the candidates) before step 1."
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
