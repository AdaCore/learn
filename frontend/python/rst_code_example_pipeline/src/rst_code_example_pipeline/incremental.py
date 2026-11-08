from __future__ import annotations

from dataclasses import dataclass
import os
from pathlib import Path
import stat
import subprocess
from typing import Any

from . import blocks
from . import extraction_cache
from . import identities
from . import inventory
from . import toolchain_setup


@dataclass
class Selection:
    changed: list[str]
    removed: list[str]
    reasons: dict[str, str]


@dataclass
class _Scope:
    files: set[Path]
    directories: set[Path]

    def contains(self, path: Path) -> bool:
        return path in self.files or any(path.is_relative_to(root)
                                         for root in self.directories)


def _scope(paths: list[str], store: inventory.Inventory) -> _Scope:
    files: set[Path] = set()
    directories: set[Path] = set()
    for name in paths:
        path = Path(name).resolve()
        try:
            mode = path.stat().st_mode
        except FileNotFoundError:
            if path.suffix.lower() != ".rst" and str(path) not in store.sources:
                raise ValueError("Missing incremental scope: " + str(path))
            files.add(path)
        else:
            if stat.S_ISDIR(mode):
                directories.add(path)
            elif stat.S_ISREG(mode):
                files.add(path)
            else:
                raise ValueError("Invalid incremental scope: " + str(path))
    return _Scope(files, directories)


def _git(arguments: list[str], directory: Path) -> bytes:
    result = subprocess.run(["git", "-C", str(directory), *arguments],
                            stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    if result.returncode:
        raise ValueError("Git selection failed: " + os.fsdecode(result.stderr).strip())
    return result.stdout


def _git_selection(scope: _Scope, revision: str,
                   invocation: Path) -> tuple[set[Path], set[Path]]:
    output = _git(["rev-parse", "--show-toplevel"], invocation)
    root = Path(os.fsdecode(output[:-1] if output.endswith(b"\n") else output)).resolve()
    if any(not path.is_relative_to(root) for path in scope.files | scope.directories):
        raise ValueError("Incremental source scope is outside the Git worktree")
    commit = _git(["rev-parse", "--verify", "--end-of-options", revision + "^{commit}"],
                  root).decode("ascii").strip()

    def paths(arguments: list[str]) -> set[Path]:
        return {(root / os.fsdecode(name)).resolve()
                for name in _git(arguments, root).split(b"\0") if name}

    tracked = paths(["ls-files", "--cached", "-z"])
    untracked = paths(["ls-files", "--others", "--exclude-standard", "-z"])
    changed = paths(["diff", "--name-only", "-z", "--no-renames", commit, "--"])
    supported = lambda path: scope.contains(path) and (
        path.suffix.lower() == ".rst" or path in scope.files)
    return ({path for path in tracked | untracked if supported(path)},
            {path for path in changed | untracked if supported(path)})


def _current(store: inventory.Inventory, source: str,
             provenance: dict[str, Any],
             tools: dict[tuple[str, ...], dict[str, str] | None]) -> str | None:
    entry = store.sources.get(source)
    if entry is None:
        return "missing baseline"
    if not entry["complete"]:
        return "incomplete baseline"
    if entry.get("extraction") != provenance:
        return "extractor or configuration changed"
    if inventory.digest(Path(source).read_bytes()) != entry["sha256"]:
        return "source bytes changed"
    for reference, record in entry["records"].items():
        path = (store.root / reference).resolve()
        if not path.is_relative_to(store.root):
            return "output escapes build directory"
        if inventory.digest(path.read_bytes()) != record["metadata_sha256"]:
            return "metadata changed"
        names = {item.name for item in path.parent.iterdir()
                 if item.is_file() and item.suffix in {".adb", ".ads", ".c", ".h", ".gpr", ".adc"}}
        if (not names.issubset(record["files"]) or
                identities.source_snapshot(path.parent, record["files"]) != record["files"]):
            return "materialized inputs changed"
        block = blocks.CodeBlock(**record["block"])
        saved = block.extraction
        if not isinstance(saved, dict):
            return "unknown chopping provenance"
        if block.manual_chop:
            current = extraction_cache.inputs(block)
        else:
            key = tuple(block.gnat_version)
            if key not in tools:
                try:
                    toolchain_setup.set_toolchain(block)
                    tools[key] = extraction_cache._tool_identity()
                finally:
                    toolchain_setup.reset_toolchain()
            tool = tools[key]
            if tool is None:
                return "unknown chopping tool"
            current = extraction_cache.inputs(block, tool_identity=tool)
        if current is None or current != saved.get("inputs"):
            return "chopping inputs or tool changed"
    return None


def select(build_dir: str | Path, paths: list[str],
           changed_files: list[str] | None = None,
           since_commit: str | None = None, force: bool = False) -> Selection:
    if (changed_files is None) == (since_commit is None):
        raise ValueError("Select exactly one incremental mode")
    if not paths:
        raise ValueError("Incremental extraction requires a source scope")
    if changed_files is not None and not changed_files:
        raise ValueError("Changed-files mode requires at least one path")
    invocation = Path.cwd()
    store = inventory.Inventory(build_dir)
    scope = _scope(paths, store)
    if since_commit is not None:
        candidates, hints = _git_selection(scope, since_commit, invocation)
    else:
        candidates = set(scope.files)
        for directory in scope.directories:
            candidates.update(path.resolve() for path in directory.rglob("*")
                              if path.suffix.lower() == ".rst" and path.is_file()
                              and scope.contains(path.resolve()))
        hints = {Path(name).resolve() for name in changed_files or []}
        for path in hints:
            if not scope.contains(path):
                raise ValueError("Changed file is outside source scope: " + str(path))
            if path.suffix.lower() != ".rst" and path not in scope.files:
                raise ValueError("Changed file is not an RST source: " + str(path))
    candidates.update(Path(source) for source in store.sources if scope.contains(Path(source)))
    candidates.update(hints)
    provenance = extraction_cache.source_provenance()
    tools: dict[tuple[str, ...], dict[str, str] | None] = {}
    changed: list[str] = []
    removed: list[str] = []
    reasons: dict[str, str] = {}
    for path in sorted(candidates):
        source = str(path)
        try:
            mode = path.stat().st_mode
        except FileNotFoundError:
            removed.append(source)
            reasons[source] = "source removed"
            continue
        except OSError:
            reason = "source is unavailable"
        else:
            if not stat.S_ISREG(mode):
                raise ValueError("Incremental source is not a regular file: " + source)
            try:
                reason = ("forced extraction" if force else
                          "selected change" if path in hints else
                          _current(store, source, provenance, tools))
            except (OSError, ValueError, TypeError, RuntimeError):
                reason = "baseline inputs are unavailable"
        if reason is not None:
            changed.append(source)
            reasons[source] = reason
    return Selection(changed, removed, reasons)
