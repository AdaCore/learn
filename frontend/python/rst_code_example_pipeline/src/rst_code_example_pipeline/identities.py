"""Identify source occurrences, describe their files, and locate their records.

The [extract_projects.analyze_file() function](extract_projects.py) uses these
helpers to keep separate source combinations for repeated code blocks. Consumers can locate
a saved block by its original document, project, line range, and text digest.
For a source-checkout explanation of these relationships, see
[source occurrences](../../ARCHITECTURE.md#keeping-the-sources-for-each-occurrence).
"""

from __future__ import annotations

from collections.abc import Iterable
import hashlib
import json
from pathlib import Path

from . import blocks
from . import constants


def source_path(filename: str) -> str:
    """Return an absolute source filename with symbolic links resolved.

    Relative input is interpreted from the current working directory. The
    file need not exist. Resolution follows [Path.resolve()](https://docs.python.org/3/library/pathlib.html#pathlib.Path.resolve),
    and path-resolution errors propagate to the caller. Extraction, selection
    validation, and record lookup use this form when comparing source names.
    """
    return str(Path(filename).resolve())


def occurrence_id(block: blocks.CodeBlock, ordinal: int) -> str:
    """Identify a block by its source filename, project, and original position.

    Args:
        block (blocks.CodeBlock): The [block description](blocks.py), whose
            source filename is normalized by [source_path()](identities.py)
            and combined with its project name.
        ordinal (int): Zero-based position assigned before selecting active
            blocks. The caller must keep that original position when checking
            only part of a parsed document.

    Returns:
        str: A hexadecimal digest of source path, project, and ordinal.
        Block text is not included. Full and targeted extraction of the same
        parsed input therefore agree, while inserting earlier blocks can
        change the identity.

    Note:
        Path-resolution and serialization errors propagate to the caller.
    """
    identity = [source_path(block.rst_file), block.project, ordinal]
    return hashlib.sha256(json.dumps(identity).encode("utf-8")).hexdigest()


def source_snapshot(directory: str | Path,
                    filenames: Iterable[str]) -> dict[str, str]:
    """Return source filenames mapped to digests of their file contents.

    Args:
        directory (str | Path): Base directory for relative source filenames.
        filenames (Iterable[str]): Names to read. Repeated names are read once;
            absolute paths are used as given rather than confined to directory.

    Returns:
        dict[str, str]: Distinct names in sorted order, each mapped to the
        hexadecimal [SHA-256 digest](https://docs.python.org/3/library/hashlib.html#hashlib.sha256)
        of the file's bytes. The extractor records this information as [CodeBlock.effective_sources](blocks.py).

    Note:
        Reading errors propagate. This function reads contents; it neither
        copies sources nor changes a stored block. The digest uses
        [hashlib.sha256()](https://docs.python.org/3/library/hashlib.html#hashlib.sha256).
    """
    directory = Path(directory)
    return {name: hashlib.sha256((directory / name).read_bytes()).hexdigest()
            for name in sorted(set(filenames))}


def find_block_directory(build_dir: str | Path, project: str,
                         rst_file: str, line_number: int,
                         text_hash_short: str,
                         base_project_dir: str = "projects",
                         text_sha256: str | None = None) -> Path | None:
    """Return the unique directory whose stored block matches a source location.

    The function searches the project's text-hash directory and its suffixed
    variants, then reads their block information. It does not compare
    ``occurrence_id``, inspect source contents, or establish that checks are
    up to date.

    Args:
        build_dir (str | Path): Root containing the extracted project tree.
        project (str): Dotted project name to match in the stored block.
        rst_file (str): Requested document path. Relative input is resolved
            from the caller's current working directory. Relative source
            paths in older stored blocks are instead based on build_dir.
        line_number (int): Zero-based line index in the original source
            document. A match requires line_start <= line_number < line_end.
        text_hash_short (str): Block-text digest to match in the saved record
            and in the directory-name prefix.
        base_project_dir (str): Project subtree below build_dir; defaults to
            ``projects``. Dots in project become path separators.

    Returns:
        Path, optional: The resolved directory if exactly one readable record
        matches project, normalized source path, line range, and text digest.
        Returns None for no match, multiple matches, or an OSError or ValueError
        encountered while searching the project root. Unreadable candidate
        records raising either of those errors are ignored.

    Note:
        Other loader or path-resolution errors can propagate. For an optional
        source-checkout explanation, see
        [record lookup](../../ARCHITECTURE.md#finding-a-record-for-a-source-location).
    """
    root = Path(build_dir) / base_project_dir / project.replace(".", "/")
    matches: list[Path] = []
    try:
        if not root.is_dir():
            return None
        requested_source = source_path(rst_file)
        for directory in sorted(root.iterdir()):
            if not directory.is_dir() or not (
                    directory.name == text_hash_short or
                    directory.name.startswith(text_hash_short + "-")):
                continue
            try:
                block = blocks.CodeBlock.from_json_file(
                    str(directory / constants.BLOCK_INFO_FILENAME))
                if (block is not None and block.project == project and
                        block.text_hash_short == text_hash_short and
                        isinstance(block.rst_file, str) and
                        type(block.line_start) is int and
                        type(block.line_end) is int and
                        source_path(str(Path(build_dir) / block.rst_file)) == requested_source and
                        block.line_start <= line_number < block.line_end):
                    if text_sha256 is not None:
                        if not isinstance(block.text, str):
                            continue
                        actual_text_sha256 = hashlib.sha256(
                            block.text.encode("utf-8")).hexdigest()
                        if actual_text_sha256 != text_sha256:
                            continue
                    matches.append(directory.resolve())
            except (OSError, ValueError):
                continue
    except (OSError, ValueError):
        return None
    return matches[0] if len(matches) == 1 else None
