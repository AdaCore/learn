"""Describe complete examples and locate their saved records.

[extract_projects.analyze_file()](extract_projects.py) uses
[example_bytes()](identities.py) to calculate accumulated SHA-512 and MD5
digests from the source files, generated configuration, and requested operations.
Consumers locate saved output by document, project, source position, and an
optional digest of the displayed body, then read that public reference from
[CodeBlock.accumulated_text_hash_short](blocks.py).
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


def example_directory_name(block: blocks.CodeBlock) -> str:
    """Name a prepared example or its copy for diagnostic checks.

    A diagnostic copy includes the block's source location in its name so
    blocks with identical available inputs can be checked independently.
    """
    assert block.accumulated_text_hash_short is not None
    if not block.accumulation_failures:
        return block.accumulated_text_hash_short
    location_and_inputs = json.dumps(
        [block.rst_file, block.line_start, block.accumulated_text_hash_short])
    return "incomplete-" + hashlib.md5(location_and_inputs.encode("utf-8")).hexdigest()


def source_snapshot(directory: str | Path,
                    filenames: Iterable[str]) -> dict[str, str]:
    """Return source filenames mapped to digests of their file contents.

    Args:
        directory (str | Path): Base directory for relative source filenames.
        filenames (Iterable[str]): Names to read. Repeated names are read once;
            absolute paths are used as given rather than confined to directory.

    Returns:
        dict[str, str]: Distinct names in sorted order, each mapped to the
        hexadecimal [SHA-512 digest](https://docs.python.org/3/library/hashlib.html#hashlib.sha512)
        of the file's bytes. The extractor records this information as [CodeBlock.effective_sources](blocks.py).

    Note:
        Reading errors propagate. This function reads contents; it neither
        copies sources nor changes a stored block. The digest uses
        [hashlib.sha512()](https://docs.python.org/3/library/hashlib.html#hashlib.sha512).
    """
    directory = Path(directory)
    return {name: hashlib.sha512((directory / name).read_bytes()).hexdigest()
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
    SHA-512 and MD5 for the two accumulated fields in [CodeBlock](blocks.py).
    The MD5 names the public directory. Extraction compares these complete
    bytes when detecting a collision; a public reference is not a security
    credential. The local text digests are independent of this encoding.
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


def saved_example_bytes(directory: str | Path, block: blocks.CodeBlock) -> bytes:
    """Read a saved example's complete inputs for accumulated-digest validation.

    block supplies the names in effective_sources, or source_files when no
    accumulated source map is available. Include regular project and
    configuration files immediately inside directory with the suffixes .gpr
    and .adc. The recorded source names keep compiler-generated source files
    from becoming inputs. Logs, object files, and generated subdirectories
    do not enter the input.

    [example_bytes()](identities.py) supplies the canonical encoding and checks
    that every filename remains within directory. Filesystem, malformed-field,
    and encoding errors propagate. The returned bytes describe the saved files;
    they do not establish that the original document's dependencies are current.
    """
    root = Path(directory)
    names = set(block.effective_sources or block.source_files)
    names.update(path.name for path in root.iterdir()
                 if path.is_file() and path.suffix in
                 {".gpr", ".adc"})
    return example_bytes(root, block, names)


def find_block_directory(build_dir: str | Path, project: str,
                         rst_file: str, line_number: int,
                         accumulated_text_hash_short: str | None,
                         base_project_dir: str = "projects",
                         text_hash: str | None = None) -> Path | None:
    """Return the unique directory whose stored block matches a source location.

    The function reads saved block information in the project directory.
    Supply None for accumulated_text_hash_short when the public reference is
    unknown; the returned record supplies it. An optional text_hash compares
    the actual saved block text. A candidate's accumulated_text_hash must match
    the SHA-512 of [saved_example_bytes()](identities.py), so a matching MD5 path
    alone does not validate its contents. This does not establish that the
    current source document's dependencies or checking results are up to date.

    Args:
        build_dir (str | Path): Root containing the extracted project tree.
        project (str): Dotted project name to match in the stored block.
        rst_file (str): Requested document path. Relative input is resolved
            from the caller's current working directory. Relative source
            paths in older stored blocks are instead based on build_dir.
        line_number (int): Zero-based line index in the original source
            document. A match requires line_start <= line_number < line_end.
        accumulated_text_hash_short (str, optional): Known complete-example MD5
            reference, or None to search by source location and current body.
            Extraction sets [CodeBlock.accumulated_text_hash_short](blocks.py) from the
            complete example, so hashing the displayed body cannot supply it.
        base_project_dir (str): Project subtree below build_dir; defaults to
            ``projects``. Dots in project become path separators.
        text_hash (str, optional): Full lowercase hexadecimal
            [SHA-512 digest](https://docs.python.org/3/library/hashlib.html#hashlib.sha512)
            of the caller's current block text encoded as UTF-8, including any
            trailing newline. When supplied, the function requires the saved block's text field
            to contain a string. It encodes that string as UTF-8 and computes
            its SHA-512 digest for comparison with text_hash, following the local
            [CodeBlock.text_hash](blocks.py) convention. It applies no line-ending
            or whitespace normalization and uses no stored digest field for this
            comparison.
            None omits this additional text comparison.

    Returns:
        Path, optional: The resolved directory if exactly one readable record
        matches project, normalized source path, line range, and any supplied
        public reference and text digest, with a valid accumulated SHA-512 for
        its actual saved input files.
        The function returns None if no record matches, including when body
        digests differ, or when several records match. It also returns None if
        searching the project root raises OSError or ValueError. Candidate records
        raising either error or TypeError for malformed input fields are ignored.

    Note:
        text_hash follows base_project_dir, so callers can keep the existing
        positional arguments. Records without both accumulated digests cannot
        identify a verified complete example. A matching body does not validate
        the current source document's preceding declarations,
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
                    accumulated_text_hash_short is not None and
                    directory.name != accumulated_text_hash_short):
                continue
            try:
                block = blocks.CodeBlock.from_json_file(
                    str(directory / constants.BLOCK_INFO_FILENAME))
                if (block is not None and not block.accumulation_failures and
                        block.project == project and
                        block.accumulated_text_hash_short == directory.name and
                        (accumulated_text_hash_short is None or
                         block.accumulated_text_hash_short == accumulated_text_hash_short) and
                        isinstance(block.rst_file, str) and
                        type(block.line_start) is int and
                        type(block.line_end) is int and
                        source_path(str(Path(build_dir) / block.rst_file)) == requested_source and
                        block.line_start <= line_number < block.line_end):
                    if (not isinstance(block.accumulated_text_hash, str) or
                            hashlib.sha512(saved_example_bytes(directory, block)).hexdigest()
                            != block.accumulated_text_hash):
                        continue
                    if text_hash is not None:
                        if not isinstance(block.text, str):
                            continue
                        actual_text_hash = hashlib.sha512(
                            block.text.encode("utf-8")).hexdigest()
                        if actual_text_hash != text_hash:
                            continue
                    matches.append(directory.resolve())
            except (OSError, ValueError, TypeError):
                continue
    except (OSError, ValueError):
        return None
    return matches[0] if len(matches) == 1 else None
