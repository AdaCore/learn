"""Select, restore, or archive saved results for the e-book workflow.

Quick builds prefer successful results from their own source branch, then
main, then another branch. The checking command still validates each saved
result against the current example inputs. Pushes to main never restore state.
"""

import argparse
import hashlib
import json
import os
from pathlib import Path, PurePosixPath
import platform
import sys
import tarfile
import tempfile
from urllib.parse import urlencode
from urllib.request import Request, urlopen

from rst_code_example_pipeline.catalog import SCHEMA


WORKFLOW = ".github/workflows/sphinx-books-tests.js.yml"


def artifact_name(root: Path) -> str:
    """Group snapshots by catalog format and execution environment.

    The catalog stores absolute chapter paths. The pipeline checks individual
    examples against the current chapters and toolchain after restoration.
    """
    compatibility = (
        SCHEMA,
        str(root.resolve()),
        sys.version,
        platform.machine(),
        platform.libc_ver(),
        os.environ.get("RUNNER_OS", ""),
        os.environ.get("RUNNER_ARCH", ""),
        os.environ.get("ImageOS", ""),
    )
    digest = hashlib.sha256(json.dumps(compatibility).encode()).hexdigest()
    return "learn-example-results-v1-" + digest


def api(path: str) -> dict:
    """Read GitHub API metadata with the workflow's read-only token."""
    request = Request(os.environ["GITHUB_API_URL"] + path, headers={
        "Authorization": "Bearer " + os.environ["GH_TOKEN"],
        "Accept": "application/vnd.github+json",
        "X-GitHub-Api-Version": "2022-11-28",
    })
    with urlopen(request, timeout=20) as response:
        return json.load(response)


def find_artifact(name: str) -> dict | None:
    """Find the newest successful artifact in the preferred branch order."""
    repository = os.environ["GITHUB_REPOSITORY"]
    candidates = []
    page = 1
    while True:
        query = urlencode({"name": name, "per_page": 100, "page": page})
        batch = api(f"/repos/{repository}/actions/artifacts?{query}")["artifacts"]
        candidates.extend(item for item in batch if not item["expired"]
                          and str(item["workflow_run"]["id"]) != os.environ["GITHUB_RUN_ID"])
        if len(batch) < 100:
            break
        page += 1

    def priority(item: dict) -> int:
        run = item["workflow_run"]
        source = str(run["head_repository_id"]), run["head_branch"]
        if source == (os.environ["LEARN_HEAD_REPOSITORY_ID"],
                      os.environ["LEARN_HEAD_BRANCH"]):
            return 0
        if source == (os.environ["GITHUB_REPOSITORY_ID"], "main"):
            return 1
        return 2

    candidates.sort(key=lambda item: item["created_at"], reverse=True)
    candidates.sort(key=priority)
    for item in candidates:
        run_id = item["workflow_run"]["id"]
        run = api(f"/repos/{repository}/actions/runs/{run_id}")
        if (run["status"] == "completed" and run["conclusion"] == "success"
                and run["path"] == WORKFLOW):
            return item
    return None


def select(root: Path) -> None:
    """Write artifact action inputs, or leave restoration disabled for a cold run."""
    name = artifact_name(root)
    with open(os.environ["GITHUB_OUTPUT"], "a") as output:
        output.write(f"artifact_name={name}\n")
    if (os.environ["GITHUB_EVENT_NAME"] == "push"
            and os.environ["GITHUB_REF"] == "refs/heads/main"):
        print("Full e-book build: check every example from a clean directory.")
        return
    try:
        item = find_artifact(name)
    except (OSError, ValueError, KeyError) as error:
        print(f"::warning::Cannot look up saved examples; rebuilding all examples: {error}")
        return
    if item is None:
        print("Quick e-book build: no compatible saved results; rebuilding all examples.")
        return
    run = item["workflow_run"]
    with open(os.environ["GITHUB_OUTPUT"], "a") as output:
        output.write(f"artifact_id={item['id']}\nrun_id={run['id']}\n")
    print(f"Quick e-book build: reuse results from {run['head_branch']} (run {run['id']}).")


def restore(archive: Path, destination: Path) -> None:
    """Restore a complete snapshot, or discard it and allow a cold rebuild."""
    destination.parent.mkdir(parents=True, exist_ok=True)
    if destination.exists():
        raise ValueError("Restore results only after cleaning the build directory")
    try:
        with tempfile.TemporaryDirectory(dir=destination.parent) as staging:
            with tarfile.open(archive) as saved:
                for member in saved.getmembers():
                    parts = PurePosixPath(member.name).parts
                    if not parts or parts[0] != "test_output" or ".." in parts:
                        raise ValueError("Unexpected path in example-results archive")
                saved.extractall(staging, filter="data")
            restored = Path(staging) / "test_output"
            if restored.is_symlink() or not restored.is_dir():
                raise ValueError("Example-results archive has no test_output directory")
            restored.rename(destination)
    except (OSError, ValueError, tarfile.TarError) as error:
        print(f"::warning::Cannot restore saved examples; rebuilding all examples: {error}")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("command", choices=("select", "restore", "pack"))
    parser.add_argument("--archive", type=Path)
    args = parser.parse_args()
    root = Path(__file__).resolve().parents[2]
    build = root / "frontend/dist/test_output"
    if args.command == "select":
        select(root)
    elif args.archive is None:
        parser.error("--archive is required for restore and pack")
    elif args.command == "restore":
        restore(args.archive, build)
    else:
        # Tar retains hidden pipeline state and file modes inside the artifact.
        with tarfile.open(args.archive, "w") as archive:
            archive.add(build, arcname="test_output")


if __name__ == "__main__":
    main()
