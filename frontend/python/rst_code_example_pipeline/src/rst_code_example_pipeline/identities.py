"""Describe complete examples and locate their saved records.

[extract_projects.analyze_file()](extract_projects.py) uses
[example_bytes()](identities.py) to calculate a public MD5 reference from the
accumulated source files, generated configuration, and requested operations.
Consumers locate saved output by document, project, source position, and an
optional digest of the displayed body, then read that public reference from
[CodeBlock.text_hash_short](blocks.py).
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


def example_settings(block: blocks.CodeBlock) -> dict:
    """Return the declarations included in [example_bytes()](identities.py).

    Unordered classes and buttons are sorted and deduplicated. Compiler
    switches and requested version lists keep their order. Project location,
    document position, and extraction and checking state are excluded.
    """
    settings = {name: getattr(block, name) for name in (
        "language", "main_file", "gnat_version", "gnatprove_version",
        "gprbuild_version", "compiler_switches", "classes", "manual_chop",
        "buttons", "no_check", "syntax_only", "run_it", "compile_it", "prove_it",
        "project_filename", "spark_project_filename", "project_main_file")}
    for name in ("classes", "buttons"):
        settings[name] = sorted(set(settings[name]))
    return settings


def example_bytes(directory: str | Path, block: blocks.CodeBlock,
                  filenames: Iterable[str]) -> bytes:
    """Encode a complete example independently of its checkout and source location.

    The input contains a version marker, sorted-key JSON describing the requested
    operations, and each distinct relative filename followed by its exact bytes.
    Names are sorted, use forward slashes, and cannot escape directory. Each
    variable-length value starts with its unsigned eight-byte big-endian byte
    length. This framing distinguishes file boundaries even for binary contents.

    The caller supplies all accumulated sources and generated project files.
    Source locations, extraction provenance, results, and stored hashes are
    excluded. Reading and encoding errors propagate; invalid names raise ValueError.
    [extract_projects.analyze_file()](extract_projects.py) hashes these bytes with
    MD5 for the public directory name and compares the bytes when detecting a
    collision. This value is a lookup reference, not a security credential.
    """
    settings = example_settings(block)
    encoded = bytearray(b"rst-code-example\x00v1\x00")

    def append(value: bytes) -> None:
        encoded.extend(len(value).to_bytes(8, "big"))
        encoded.extend(value)

    append(json.dumps(settings, sort_keys=True, ensure_ascii=True,
                      separators=(",", ":")).encode("utf-8"))
    root = Path(directory).resolve()
    for name in sorted(set(filenames)):
        path = Path(name)
        if (path.is_absolute() or path.as_posix() != name or
                ".." in path.parts or not path.parts or
                not (root / path).resolve().is_relative_to(root)):
            raise ValueError("Example filename must be relative: " + name)
        append(name.encode("utf-8"))
        append((root / path).read_bytes())
    return bytes(encoded)


def find_block_directory(build_dir: str | Path, project: str,
                         rst_file: str, line_number: int,
                         text_hash_short: str | None,
                         base_project_dir: str = "projects",
                         text_sha256: str | None = None) -> Path | None:
    """Return the unique directory whose stored block matches a source location.

    The function reads saved block information in the project directory.
    Supply None for text_hash_short when the public reference is unknown; the
    returned record supplies it. An optional text_sha256 adds a comparison with
    the actual saved block text. The function does not inspect accumulated
    files or establish that checks are up to date.

    Args:
        build_dir (str | Path): Root containing the extracted project tree.
        project (str): Dotted project name to match in the stored block.
        rst_file (str): Requested document path. Relative input is resolved
            from the caller's current working directory. Relative source
            paths in older stored blocks are instead based on build_dir.
        line_number (int): Zero-based line index in the original source
            document. A match requires line_start <= line_number < line_end.
        text_hash_short (str, optional): Known public MD5 reference to match,
            or None to search by source location and optional current body.
            Extraction sets [CodeBlock.text_hash_short](blocks.py) from the
            complete example, so hashing the displayed body cannot supply it.
        base_project_dir (str): Project subtree below build_dir; defaults to
            ``projects``. Dots in project become path separators.
        text_sha256 (str, optional): Lowercase hexadecimal
            [SHA-256 digest](https://docs.python.org/3/library/hashlib.html#hashlib.sha256)
            of the caller's current block text encoded as UTF-8, including any
            trailing newline. When supplied, the function requires the saved block's text field
            to contain a string. It encodes that string as UTF-8 and computes
            its SHA-256 digest for comparison with text_sha256. It applies no line-ending
            or whitespace normalization and uses no stored digest field for this
            comparison.
            None omits this additional text comparison.

    Returns:
        Path, optional: The resolved directory if exactly one readable record
        matches project, normalized source path, line range, and any supplied
        public reference and text digest.
        The function returns None if no record matches, including when body
        digests differ, or when several records match. It also returns None if
        searching the project root raises OSError or ValueError. Candidate records
        raising either error are ignored.

    Note:
        text_sha256 follows base_project_dir, so callers can keep the existing
        positional arguments. Older records need no new metadata field when their
        actual text matches. A matching body does not validate preceding sources,
        current tools, or checking results; rerun extraction and checking after
        changing those inputs. Other loader or path-resolution errors can propagate.
    """
    root = Path(build_dir) / base_project_dir / project.replace(".", "/")
    matches: list[Path] = []
    try:
        if not root.is_dir():
            return None
        requested_source = source_path(rst_file)
        for directory in sorted(root.iterdir()):
            if not directory.is_dir() or directory.name == "latest" or (
                    text_hash_short is not None and
                    directory.name != text_hash_short):
                continue
            try:
                block = blocks.CodeBlock.from_json_file(
                    str(directory / constants.BLOCK_INFO_FILENAME))
                if (block is not None and block.project == project and
                        block.text_hash_short == directory.name and
                        (text_hash_short is None or block.text_hash_short == text_hash_short) and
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
