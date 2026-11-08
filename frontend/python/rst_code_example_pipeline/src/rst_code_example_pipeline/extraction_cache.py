from __future__ import annotations

from collections.abc import Callable
from dataclasses import dataclass
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
from typing import Any

from . import blocks
from . import fmt_utils
from . import toolchain_info
from .resource import Resource


STATE_DIRECTORY = ".rst_pipeline"


def _digest(text: str) -> str:
    return hashlib.sha256(text.encode("utf-8")).hexdigest()


def _tool_identity() -> dict[str, str] | None:
    executable = shutil.which("gnatchop")
    if executable is None:
        return None
    try:
        path = Path(executable).resolve(strict=True)
        result = subprocess.run([str(path), "--version"], check=True,
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                                text=True, timeout=5)
        version = result.stdout.partition("\n")[0].strip()
        if not version or version == "<unknown>":
            return None
        return {"path": str(path), "version": version}
    except (OSError, ValueError, subprocess.SubprocessError):
        return None


def inputs(block: blocks.CodeBlock) -> dict[str, Any] | None:
    tool = None if block.manual_chop else _tool_identity()
    if not block.manual_chop and tool is None:
        return None
    try:
        package = Path(__file__).parent
        revision = {
            name: hashlib.sha256((package / name).read_bytes()).hexdigest()
            for name in ("blocks.py", "chop.py", "resource.py", "constants.py",
                         "extract_projects.py", "extraction_cache.py",
                         "toolchain_setup.py", "toolchain_info.py", "data/toolchain.ini")
        }
        identity = {
            "schema": 1,
            "text_sha256": _digest(block.text),
            "language": block.language,
            "manual_chop": block.manual_chop,
            "compiler_switches": block.compiler_switches,
            "gnat_selection": block.gnat_version if not block.manual_chop else None,
            "tool": tool,
            "revision": revision,
            "configuration": {
                "paths": dict(toolchain_info.TOOLCHAIN_PATH),
                "defaults": dict(toolchain_info.DEFAULT_VERSION),
                "versions": {name: list(versions) for name, versions in
                             toolchain_info.TOOLCHAINS.items()},
            },
        }
        return json.loads(json.dumps(identity, sort_keys=True))
    except (OSError, TypeError, ValueError):
        return None


@dataclass
class Contribution:
    sources: list[Resource]
    provenance: dict[str, Any] | None
    key: str | None
    reused: bool = False


class SourceCache:
    def __init__(self, build_dir: str | Path, force: bool = False) -> None:
        self.root = Path(build_dir).resolve()
        self.directory = self.root / STATE_DIRECTORY / "extraction"
        self.force = force

    def _safe_directory(self) -> bool:
        try:
            return self.directory.resolve().is_relative_to(self.root)
        except (OSError, ValueError, RuntimeError):
            return False

    def prepare(self, block: blocks.CodeBlock,
                expand: Callable[[], list[Resource]]) -> Contribution:
        identity = inputs(block)
        key = (_digest(json.dumps(identity, sort_keys=True))
               if identity is not None else None)
        provenance = {"key": key, "inputs": identity} if key is not None else None
        if key is not None and not self._safe_directory():
            fmt_utils.warning(str(self.directory), "Extraction cache escapes the build directory; reuse disabled")
            key = None
        if key is not None and not self.force:
            path = self.directory / (key + ".json")
            try:
                if path.is_file():
                    record = json.loads(path.read_text())
                    if (not isinstance(record, dict) or type(record.get("schema")) is not int or
                            record.get("schema") != 1 or
                            record.get("inputs") != identity or record.get("key") != key or
                            _digest(json.dumps(record.get("inputs"), sort_keys=True)) != key or
                            not isinstance(record.get("sources"), list) or not record["sources"]):
                        raise ValueError("Invalid extraction cache record")
                    sources = []
                    for source in record["sources"]:
                        if not isinstance(source, dict):
                            raise ValueError("Invalid cached source")
                        name, content = source.get("name"), source.get("content")
                        if (not isinstance(name, str) or Path(name).name != name or
                                Path(name).suffix not in {".adb", ".ads", ".c", ".h"} or
                                not isinstance(content, str) or
                                source.get("sha256") != _digest(content)):
                            raise ValueError("Invalid cached source content")
                        sources.append(Resource(name, [content]))
                    return Contribution(sources, provenance, key, reused=True)
            except (OSError, TypeError, ValueError, RecursionError) as error:
                fmt_utils.warning(str(path), "Rebuilding damaged extraction cache: " + str(error))
        return Contribution(expand(), provenance, key)

    def publish(self, contribution: Contribution) -> None:
        if contribution.key is None or contribution.reused:
            return
        temporary: str | None = None
        try:
            if not self._safe_directory():
                raise ValueError("Extraction cache escapes the build directory")
            if not contribution.sources or contribution.provenance is None:
                raise ValueError("Incomplete extracted source contribution")
            if (len(contribution.key) != 64 or
                    any(character not in "0123456789abcdef" for character in contribution.key) or
                    contribution.provenance.get("key") != contribution.key or
                    _digest(json.dumps(contribution.provenance["inputs"], sort_keys=True)) !=
                    contribution.key):
                raise ValueError("Invalid extraction cache identity")
            record = {
                "schema": 1,
                "key": contribution.key,
                "inputs": contribution.provenance["inputs"],
                "sources": [{"name": source.basename, "content": source.content,
                             "sha256": _digest(source.content)}
                            for source in contribution.sources],
            }
            self.directory.mkdir(parents=True, exist_ok=True)
            with tempfile.NamedTemporaryFile(mode="w", dir=self.directory,
                                             prefix=".pending-", delete=False) as output:
                temporary = output.name
                json.dump(record, output, sort_keys=True)
            os.replace(temporary, self.directory / (contribution.key + ".json"))
            temporary = None
        except (OSError, KeyError, TypeError, ValueError) as error:
            fmt_utils.warning(str(self.directory), "Extraction cache was not saved: " + str(error))
        finally:
            if temporary is not None:
                try:
                    Path(temporary).unlink(missing_ok=True)
                except OSError as error:
                    fmt_utils.warning(temporary, "Temporary extraction cache was not removed: " + str(error))
