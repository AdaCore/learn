from __future__ import annotations

from collections.abc import Iterable
import hashlib
import json
from pathlib import Path

from . import blocks
from . import constants


def source_path(filename: str) -> str:
    return str(Path(filename).resolve())


def occurrence_id(block: blocks.CodeBlock, ordinal: int) -> str:
    identity = [source_path(block.rst_file), block.project, ordinal]
    return hashlib.sha256(json.dumps(identity).encode("utf-8")).hexdigest()


def source_snapshot(directory: str | Path,
                    filenames: Iterable[str]) -> dict[str, str]:
    directory = Path(directory)
    return {name: hashlib.sha256((directory / name).read_bytes()).hexdigest()
            for name in sorted(set(filenames))}


def find_block_directory(build_dir: str | Path, project: str,
                         rst_file: str, line_number: int,
                         text_hash_short: str,
                         base_project_dir: str = "projects") -> Path | None:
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
                    matches.append(directory.resolve())
            except (OSError, ValueError):
                continue
    except (OSError, ValueError):
        return None
    return matches[0] if len(matches) == 1 else None
