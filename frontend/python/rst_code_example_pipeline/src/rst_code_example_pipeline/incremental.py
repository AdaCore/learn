"""Choose which scoped documents need full extraction or output removal.

[select()](incremental.py) reads the build root's persistent
[inventory.Inventory](inventory.py), backed by the [Catalog](catalog.py) when
one exists. It reads known source keys and then loads only candidate source
entries. The selector combines explicit or [Git](https://git-scm.com/) change
hints with validation of every candidate's retained inputs. A complete
compatible document can remain unchanged without reparsing its text. The
extraction command uses [Selection](incremental.py) to find whole files to
process and absent sources needing cleanup. This module writes no inventory,
source snapshot, or command-selection file. Validating compiler splitting
inputs can create temporary command links in an environment used only for
probes; the context removes those links afterward. See the optional
source-checkout [incremental
explanation](../../ARCHITECTURE.md#selecting-documents-for-incremental-extraction).
"""

from __future__ import annotations

from dataclasses import dataclass, field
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
    """Hold the documents selected for one incremental invocation.

    [select()](incremental.py) populates changed with sorted normalized absolute
    source paths requiring extraction from the beginning, and removed with
    sorted absent source paths requiring output cleanup. reasons maps each
    selected path to a diagnostic explanation. Compatible unchanged sources
    and their record paths are listed in retained_records. Constructing this object does not validate the lists or
    perform extraction, cleanup, or persistence.
    """
    changed: list[str]
    removed: list[str]
    reasons: dict[str, str]
    retained_records: dict[str, list[str]]
    warnings: dict[str, list[str]] = field(default_factory=dict)


@dataclass
class _Scope:
    """Hold normalized file paths and directory roots that bound source selection.

    files contains exact paths, including eligible absent files. directories
    contains existing directory roots. [_scope()](incremental.py) constructs
    these sets from caller-supplied paths.
    """
    files: set[Path]
    directories: set[Path]

    def contains(self, path: Path) -> bool:
        """Return whether path matches a stored file path or is within a stored directory.

        The caller supplies a normalized absolute path. The predicate compares it
        with files and directories without normalizing it, checking its suffix,
        or accessing the filesystem.
        """
        return path in self.files or any(path.is_relative_to(root)
                                         for root in self.directories)


def _scope(paths: list[str], store: inventory.Inventory, *, by_content: bool = False) -> _Scope:
    """Resolve positional source scope from the caller's working directory.

    paths names explicit files or existing directories. store supplies the
    inventory source keys so an absent previously recorded file can remain in
    scope. Existing regular files accept any suffix; absent .rst paths are
    also eligible even without an inventory entry. The returned [_Scope](incremental.py)
    uses resolved absolute paths. Other missing paths and nonregular entries
    raise ValueError; path-resolution and file-inspection errors propagate.
    This function writes nothing.
    """
    known_sources = set(store.source_names())
    files: set[Path] = set()
    directories: set[Path] = set()
    for name in paths:
        path = Path(name).resolve()
        try:
            mode = path.stat().st_mode
        except FileNotFoundError:
            if not by_content and path.suffix.lower() != ".rst" and str(path) not in known_sources:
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
    """Run a Git query in directory and return its standard-output bytes.

    arguments is passed as separate command arguments after git -C directory,
    preserving literal paths. The selector uses this helper for read-only
    queries. A nonzero exit status raises ValueError containing Git's error
    output. Process-start errors propagate. The function does not change the
    caller's working directory.
    """
    result = subprocess.run(["git", "-C", str(directory), *arguments],
                            stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    if result.returncode:
        raise ValueError("Git selection failed: " + os.fsdecode(result.stderr).strip())
    return result.stdout


def _git_selection(scope: _Scope, revision: str,
                   invocation: Path) -> tuple[set[Path], set[Path]]:
    """Return scoped Git candidates and explicit change hints as absolute paths.

    scope is a resolved [_Scope](incremental.py), revision must resolve to a
    [Git commit](https://git-scm.com/docs/gitglossary#def_commit), and invocation
    is the directory from which the caller invoked the command inside its
    [worktree](https://git-scm.com/docs/gitglossary#def_worktree). All scope paths must remain in that worktree.
    The first returned set contains [tracked and nonignored untracked sources](https://git-scm.com/docs/git-status#_description).
    The second contains changes between the commit and current working tree,
    including staged and unstaged changes, plus nonignored untracked sources.
    Directory scopes accept case-insensitive .rst suffixes and explicit file
    scopes accept any suffix.

    Git paths are resolved from the worktree root. Rename detection is disabled,
    so old and new paths are handled separately within scope. Failed queries
    or scope outside the worktree raise ValueError; process and decoding errors
    can propagate. This function neither writes inventory nor extracts sources.
    """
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
    """Return a reason to refresh source, or None when its baseline can be
    retained.

    Args:
        store (inventory.Inventory): Loaded baseline for this build root.
        source (str): Normalized absolute filename of a present source.
        provenance (dict[str, Any]): Current source-level extraction information
            from [source_provenance()](extraction_cache.py).
        tools (dict): Probe results shared within this selection, keyed by the
            block's declared GNAT selection. The function adds resolved
            path/version mappings or None for an unavailable tool.

    Retention requires a complete entry, matching source-level information and
    original bytes, matching metadata and recorded output-file bytes, no extra
    recognized source/project files, and matching per-block splitting inputs.
    Saved block objects are reconstructed without parsing the source document.
    For compiler-based splitting, the first probe for a GNAT selection uses
    [toolchain_setup.environment()](toolchain_setup.py) to obtain temporary
    command links and subprocess variables. The context removes those links
    afterward. Manual splitting needs no compiler probe.

    The function writes no inventory or extracted output. Input, construction,
    and tool-selection errors can propagate for [select()](incremental.py) to
    handle; cleanup failures can also propagate. An explicit incompatibility
    returns a diagnostic string rather than raising.
    """
    entry = store.sources.get(source)
    if entry is None:
        return "missing baseline"
    if not entry["complete"]:
        return "incomplete baseline"
    if entry.get("extraction") != provenance:
        return "extractor or configuration changed"
    if inventory.digest(Path(source).read_bytes()) != entry["source_hash"]:
        return "source bytes changed"
    for reference, record in entry["records"].items():
        path = (store.root / reference).resolve()
        if not path.is_relative_to(store.root):
            return "output escapes build directory"
        if inventory.digest(path.read_bytes()) != record["metadata_hash"]:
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
        tool = None
        if not block.manual_chop:
            key = tuple(block.gnat_version)
            if key not in tools:
                with toolchain_setup.environment(block, ("gnatchop",)) as env:
                    tools[key] = extraction_cache._tool_identity(env)
            tool = tools[key]
            if tool is None:
                return "unknown chopping tool"
        current = extraction_cache.inputs(block, tool_identity=tool, provenance=provenance)
        if current is None or current != saved.get("inputs"):
            return "chopping inputs or tool changed"
    return None


def select(build_dir: str | Path, paths: list[str],
           changed_files: list[str] | None = None,
           since_commit: str | None = None, force: bool = False,
           by_content: bool = False) -> Selection:
    """Select full-source extraction and removal work within a required scope.

    Args:
        build_dir (str | Path): Root containing the persistent inventory baseline.
        paths (list[str]): Nonempty positional files/directories, resolved from the
            caller's working directory by [_scope()](incremental.py).
        changed_files (list[str], optional): Nonempty changed-file hints within scope.
            Explicit file scope accepts any suffix; other hints need a case-insensitive
            .rst suffix. This mode does not require Git.
        by_content (bool): Determine changed sources from their contents and retained
            extraction inputs. Explicitly missing files are passed to extraction so
            they report an error alongside results for the other files in scope.
        since_commit (str, optional): [Git
            commit](https://git-scm.com/docs/gitglossary#def_commit) compared with the
            current [worktree](https://git-scm.com/docs/gitglossary#def_worktree),
            including [staged, unstaged, and nonignored untracked
            sources](https://git-scm.com/docs/git-status#_description). All scope paths
            must remain within that worktree.
        force (bool): Select every present candidate for full extraction. Defaults to
            False.

    Returns:
        Selection: Sorted normalized absolute changed and removed paths with diagnostic
        reasons. Present change hints always require extraction. Other present
        candidates also require it when their baseline is missing, incomplete,
        incompatible, or unavailable. An absent candidate enters removed even when no
        earlier output exists.

    Exactly one mode is required. In changed-files mode, the function includes
    explicitly scoped files and recursively finds files with a .rst suffix
    under the scoped directories, ignoring suffix case. Git mode discovers
    tracked and nonignored untracked sources within scope. Both modes add
    change hints and earlier inventoried paths in scope. Invalid modes, scopes,
    Git input, or a nonregular candidate raise ValueError. Inventory loading or
    common extraction-information errors can also propagate before a plan is
    returned. If validating an individual baseline raises OSError, ValueError,
    TypeError, or RuntimeError, the function instead selects that file for
    extraction. If inspecting a source file's filesystem status fails for a
    reason other than the file being missing, the function selects that source
    for extraction.

    The function first discovers known source keys without loading their
    payloads, then loads only candidate source entries from an existing
    catalog. Without a catalog, legacy inventory JSON is still read and
    validated in full. Missing state remains missing: selection neither
    initializes a catalog nor imports older output. The function writes no
    inventory, output, or selection files and does not change cwd.
    Compiler-tool validation can create temporary command links for a
    subprocess environment; failure to clean those links can prevent retention.
    The caller performs the selected extraction and removal work.
    """
    if sum((changed_files is not None, since_commit is not None, by_content)) != 1:
        raise ValueError("Select exactly one incremental mode")
    if not paths:
        raise ValueError("Incremental extraction requires a source scope")
    if changed_files is not None and not changed_files:
        raise ValueError("Changed-files mode requires at least one path")
    invocation = Path.cwd()
    store = inventory.Inventory(build_dir, source_names=[])
    scope = _scope(paths, store, by_content=by_content)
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
    candidates.update(Path(source) for source in store.source_names() if scope.contains(Path(source)))
    candidates.update(hints)
    store = inventory.Inventory(build_dir, source_names=[str(path) for path in candidates])
    provenance = extraction_cache.source_provenance()
    tools: dict[tuple[str, ...], dict[str, str] | None] = {}
    changed: list[str] = []
    removed: list[str] = []
    retained_records: dict[str, list[str]] = {}
    reasons: dict[str, str] = {}
    warnings: dict[str, list[str]] = {}
    for path in sorted(candidates):
        source = str(path)
        try:
            mode = path.stat().st_mode
        except FileNotFoundError:
            if by_content and path in scope.files:
                # The ordinary extractor reports this input and still processes its siblings.
                changed.append(source)
                reasons[source] = "source is missing"
                continue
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
        else:
            retained_records[source] = list(store.sources[source]["records"])
            if messages := store.sources[source].get("parser_warnings"):
                warnings[source] = messages
    return Selection(changed, removed, reasons, retained_records, warnings)
