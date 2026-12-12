"""Select, restore, or archive saved results for the e-book workflow.

Quick builds prefer results from their own branch. A pull request can also
reuse a push to its target branch if that commit is in the PR head's history.
Pushes to the base repository's main branch provide the fallback for everyone
and always start clean. The checker validates each result against current inputs.
"""

import argparse
import hashlib
from http.client import HTTPException
import json
import os
from pathlib import Path, PurePosixPath
import platform
import sys
import tarfile
import tempfile
from time import monotonic
from urllib.error import HTTPError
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
        metadata = json.load(response)
    if not isinstance(metadata, dict):
        raise ValueError("Expected a JSON object in GitHub API response")
    return metadata


def parent_commit_is_ancestor(repository: str, parent_sha: str, head_sha: str) -> bool:
    """Check the parent push against the PR head, before GitHub's test merge."""
    try:
        comparison = api(f"/repos/{repository}/compare/{parent_sha}...{head_sha}?per_page=1")
        return comparison["status"] in ("ahead", "identical")
    except (OSError, HTTPException, ValueError, KeyError) as error:
        print(f"::warning::Cannot verify parent commit {parent_sha}; skipping its artifact: {error}")
        return False


def find_artifact(name: str) -> dict | None:
    """Find the newest eligible success on the source branch, PR base, or main."""
    repository = os.environ["GITHUB_REPOSITORY"]
    repository_id = os.environ["GITHUB_REPOSITORY_ID"]
    main_branch = (repository_id, "main")
    ref = os.environ["GITHUB_REF"]
    source_branch = None
    if os.environ["GITHUB_EVENT_NAME"] == "pull_request":
        source_branch = (os.environ["LEARN_PR_HEAD_REPOSITORY_ID"], os.environ["GITHUB_HEAD_REF"])
    elif ref.startswith("refs/heads/"):
        source_branch = (repository_id, ref.removeprefix("refs/heads/"))
    parent_name = os.environ.get("GITHUB_BASE_REF")
    pr_head_sha = os.environ.get("LEARN_PR_HEAD_SHA")

    # Insertion order gives branch preference; timestamps order each branch.
    by_branch = {}
    if source_branch:
        by_branch[source_branch] = []
    if parent_name and pr_head_sha and parent_name != "main":
        by_branch.setdefault((repository_id, parent_name), [])
    by_branch.setdefault(main_branch, [])

    branches = ", ".join(f"{branch} (repository {repo_id})" for repo_id, branch in by_branch)
    print(f"Looking for {name}. Branches in order of preference: {branches}.", flush=True)
    page = 1
    while True:
        query = urlencode({"name": name, "per_page": 100, "page": page})
        batch = api(f"/repos/{repository}/actions/artifacts?{query}")["artifacts"]
        if not isinstance(batch, list):
            raise ValueError("Expected a list in the GitHub artifacts response")
        for item in batch:
            if not isinstance(item, dict) or item.get("expired") is not False:
                continue
            run = item.get("workflow_run")
            if not isinstance(run, dict):
                continue
            if (type(item.get("id")) is not int or type(run.get("id")) is not int
                    or type(run.get("head_repository_id")) is not int
                    or not isinstance(item.get("created_at"), str)
                    or not isinstance(run.get("head_branch"), str)
                    or str(run["id"]) == os.environ["GITHUB_RUN_ID"]):
                continue
            branch = (str(run["head_repository_id"]), run["head_branch"])
            if branch in by_branch:
                by_branch[branch].append(item)
        if len(batch) < 100:
            break
        page += 1

    for branch, candidates in by_branch.items():
        for item in sorted(candidates, key=lambda item: item["created_at"], reverse=True):
            run_id = item["workflow_run"]["id"]
            try:
                run = api(f"/repos/{repository}/actions/runs/{run_id}")
            except HTTPError as error:
                if error.code == 404:
                    # The run can disappear after its artifact was listed.
                    continue
                raise
            if (run["status"] != "completed" or run["conclusion"] != "success"
                    or run["path"] != WORKFLOW):
                continue
            if branch != source_branch:
                if run["event"] != "push":
                    continue
                if branch != main_branch and not parent_commit_is_ancestor(
                        repository, run["head_sha"], pr_head_sha):
                    continue
            return item
    return None


def select(root: Path) -> None:
    """Write artifact action inputs, or leave restoration disabled for a cold run."""
    print(f"Runner image: {os.environ.get('ImageOS', 'unknown')} "
          f"(revision {os.environ.get('ImageVersion', 'unknown')}).", flush=True)
    name = artifact_name(root)
    with open(os.environ["GITHUB_OUTPUT"], "a") as output:
        output.write(f"artifact_name={name}\n")
    if (os.environ["GITHUB_EVENT_NAME"] == "push"
            and os.environ["GITHUB_REF"] == "refs/heads/main"):
        print("Full e-book build: check every example from a clean directory.")
        return
    try:
        item = find_artifact(name)
    except (OSError, HTTPException, ValueError, KeyError) as error:
        print(f"::warning::Cannot look up saved examples; rebuilding all examples: {error}")
        return
    if item is None:
        print("Quick e-book build: no compatible saved results; rebuilding all examples.")
        return
    run = item["workflow_run"]
    with open(os.environ["GITHUB_OUTPUT"], "a") as output:
        output.write(f"artifact_id={item['id']}\nrun_id={run['id']}\n")
    print(f"Selected artifact {item['id']} from {run['head_branch']} "
          f"(repository {run['head_repository_id']}, run {run['id']}) for download.")


def restore(archive: Path, destination: Path) -> None:
    """Restore a complete snapshot, or discard it and allow a cold rebuild."""
    print(f"Restoring saved code-example results from {archive.name} to {destination} ...",
          flush=True)
    started = monotonic()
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
    else:
        print(f"Restored saved code-example results to {destination} in {monotonic() - started:.1f} s.")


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
        print(f"Packing saved code-example results from {build.relative_to(root)} ...", flush=True)
        started = monotonic()
        # Tar retains hidden pipeline state and file modes inside the artifact.
        with tarfile.open(args.archive, "w") as archive:
            archive.add(build, arcname="test_output")
            files = sum(member.isfile() or member.islnk() for member in archive.getmembers())
        size_mib = args.archive.stat().st_size / (1024 ** 2)
        print(f"Created {args.archive.name} ({size_mib:,.1f} MiB, {files:,} files) "
              f"in {monotonic() - started:.1f} s.")


if __name__ == "__main__":
    main()
