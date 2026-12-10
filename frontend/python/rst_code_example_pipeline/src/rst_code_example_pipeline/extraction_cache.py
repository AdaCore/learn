"""Reuse a block's split source contents while rebuilding its current files.

[SourceCache](extraction_cache.py) reads and writes records below the build
root's .rst_pipeline/extraction directory. A [Contribution](extraction_cache.py)
contains only this block's ordered source names and contents; preceding
blocks' sources are assembled separately by
[extract_projects._source_transaction()](extract_projects.py). Preparing a
contribution and saving a new cache record are separate operations. The
caller saves one only after the corresponding extraction writes succeed.
For an optional source-checkout overview, see
[source extraction reuse](../../ARCHITECTURE.md#reusing-source-extraction).
"""

from __future__ import annotations

from collections.abc import Callable, Mapping
from dataclasses import dataclass
import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
from typing import Any

from . import blocks
from . import compiler_inputs
from . import fmt_utils
from . import toolchain_info
from . import toolchain_setup
from .resource import Resource


STATE_DIRECTORY = ".rst_pipeline"


def _digest(text: str) -> str:
    """Return the hexadecimal hash of text encoded as UTF-8.

    Encoding errors propagate to the caller.
    """
    return hashlib.sha512(text.encode("utf-8")).hexdigest()


def _tool_identity(env: Mapping[str, str] | None = None) -> dict[str, str] | None:
    """Identify gnatchop in an optional subprocess environment.

    The function uses [toolchain_setup.executable()](toolchain_setup.py) to
    find
    [gnatchop](https://docs.adacore.com/gnat_ugn-docs/html/gnat_ugn/gnat_ugn/the_gnat_compilation_model.html#renaming-files-with-gnatchop),
    resolves its path strictly, and runs that executable with --version and a
    five-second timeout. It returns a dictionary with path and version, where
    version is the first output line with surrounding whitespace removed. env
    supplies the executable search path and subprocess variables; None uses
    current process variables. The function does not create a tool environment.
    The caller must keep any temporary command links usable for this probe.

    Returns None when no executable is found, the first output line is empty or
    exactly '<unknown>', or the probe raises OSError, ValueError, or a
    [subprocess.SubprocessError](https://docs.python.org/3/library/subprocess.html#subprocess.SubprocessError),
    including timeout or unsuccessful exit. Other errors can propagate.
    """
    executable = toolchain_setup.executable("gnatchop", env)
    if executable is None:
        return None
    try:
        path = Path(executable).resolve(strict=True)
        result = subprocess.run([str(path), "--version"], check=True,
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                                text=True, timeout=5, env=env)
        version = result.stdout.partition("\n")[0].strip()
        if not version or version == "<unknown>":
            return None
        return {"path": str(path), "version": version}
    except (OSError, ValueError, subprocess.SubprocessError):
        return None


def revision() -> dict[str, str]:
    """Return the filenames and content hashes of the extractor implementation.

    The mapping covers parsing, splitting, source objects and identities,
    shared names, extraction, this cache, [incremental selection](incremental.py),
    [inventory management](inventory.py), the [catalog implementation](catalog.py),
    toolchain setup and configuration,
    and the bundled toolchain.ini. The function reads files beside this module
    and hashes their bytes. File-reading errors propagate to the caller.
    """
    package = Path(__file__).parent
    return {name: hashlib.sha512((package / name).read_bytes()).hexdigest()
            for name in ("blocks.py", "chop.py", "resource.py", "constants.py",
                         "identities.py", "extract_projects.py", "execution.py",
                         "extraction_cache.py", "compiler_inputs.py",
                         "incremental.py", "toolchain_setup.py", "toolchain_info.py",
                         "inventory.py", "catalog.py", "data/toolchain.ini")}


def configuration() -> dict[str, Any]:
    """Return copies of the loaded toolchain paths, defaults, and version lists.

    The function initializes [toolchain_info](toolchain_info.py) when its root
    path is not yet loaded. The returned mapping has paths and defaults
    dictionaries and versions mapped to copied lists. Initialization can
    change that module's configuration state and its errors propagate. This
    function neither selects a toolchain nor probes an executable.
    """
    if "root" not in toolchain_info.TOOLCHAIN_PATH:
        toolchain_info.init_toolchain_info()
    return {"paths": dict(toolchain_info.TOOLCHAIN_PATH),
            "defaults": dict(toolchain_info.DEFAULT_VERSION),
            "versions": {name: list(versions) for name, versions in
                         toolchain_info.TOOLCHAINS.items()}}


def source_provenance() -> dict[str, Any]:
    """Return extraction information that does not require an emitted block.

    The mapping contains [revision()](extraction_cache.py),
    [configuration()](extraction_cache.py), and the interpreter's
    [sys.implementation.cache_tag](https://docs.python.org/3/library/sys.html#sys.implementation).
    Extraction saves it in each persistent source entry, including a source
    without supported blocks; incremental selection compares it before
    retaining that source. It is distinct from a block's splitting inputs.
    The function performs no compiler probe or file write. Revision and
    configuration errors propagate.
    """
    return {"revision": revision(), "configuration": configuration(),
            "python": sys.implementation.cache_tag}


def inputs(block: blocks.CodeBlock,
           tool_identity: dict[str, str] | None = None,
           env: Mapping[str, str] | None = None, *,
           provenance: dict[str, Any] | None = None) -> dict[str, Any] | None:
    """Return the input information used to identify one block's splitting work.

    Args:
        block (blocks.CodeBlock): [Block description](blocks.py) supplying
            the splitting inputs. For compiler-based splitting, provide the same
            environment used for splitting, or an identity established in that
            environment through tool_identity.
        tool_identity (dict[str, str], optional): Previously established
            gnatchop path and version from the selected toolchain. A nonempty
            mapping avoids another probe and is trusted without validation.
            None or an empty mapping allows the normal probe. Manual splitting
            ignores this argument.
        env (Mapping[str, str], optional): Environment used for an executable probe
            when tool_identity supplies none. None uses the current process
            environment. This function neither creates nor closes that environment.
        provenance (dict, optional): Source provenance already measured in this
            selection. All its blocks share the extractor revision and configuration.

    Returns:
        dict[str, Any], optional: A JSON-compatible mapping containing format
        version 1, `text_hash` (the hash of the actual block text, following
        [CodeBlock.text_hash](blocks.py)), language, manual_chop,
        compiler_switches, and loaded [toolchain_info configuration](toolchain_info.py).
        For compiler-based splitting, gnat_selection records the requested GNAT
        version, and tool contains the resolved executable path and version
        from tool_identity or [_tool_identity()](extraction_cache.py).
        Manual splitting records None for gnat_selection and tool, and needs
        no executable probe.
        Revision digests cover the parser in [blocks.py](blocks.py), splitting
        in [chop.py](chop.py), source objects in [resource.py](resource.py),
        shared names in [constants.py](constants.py), [extraction](extract_projects.py),
        [source identities](identities.py), [incremental selection](incremental.py),
        [inventory management](inventory.py), the [catalog](catalog.py), this cache,
        [toolchain setup](toolchain_setup.py), and toolchain_info
        with its [bundled configuration](data/toolchain.ini). Location, project,
        preceding source files, and supplied local and accumulated digest
        fields are not included. The local digest is recomputed from text.

        Returns None when required tool information is unavailable. It also
        returns None if reading implementation files, collecting configuration,
        hashing text, or converting the mapping to JSON raises OSError,
        TypeError, or ValueError. That disables caching for this work.

    Note:
        The function does not split or write source files. Other errors can
        propagate, including errors not handled by the executable probe.
    """
    tool = None if block.manual_chop else (tool_identity or (_tool_identity(env) if env is not None else _tool_identity()))
    if not block.manual_chop and tool is None:
        return None
    try:
        identity = {
            "schema": 1,
            "text_hash": hashlib.sha512(block.text.encode("utf-8")).hexdigest(),
            "language": block.language,
            "manual_chop": block.manual_chop,
            "compiler_switches": block.compiler_switches,
            "configuration_pragmas": ({} if block.manual_chop else
                                      compiler_inputs.configuration_pragmas(block.compiler_switches)),
            "gnat_selection": block.gnat_version if not block.manual_chop else None,
            "tool": tool,
            "revision": revision() if provenance is None else provenance["revision"],
            "configuration": configuration() if provenance is None else provenance["configuration"],
        }
        return json.loads(json.dumps(identity, sort_keys=True))
    except (OSError, TypeError, ValueError):
        return None


@dataclass
class Contribution:
    """Carry one block's source contents and the information used to cache them.

    [SourceCache.prepare()](extraction_cache.py) produces this object. It does
    not include preceding blocks' accumulated sources. Construction itself
    does not validate the supplied values.

    Attributes:
        sources (list[Resource]): Ordered [Resource objects](resource.py), each
            containing an output basename and text contents for this block.
        provenance (dict[str, Any], optional): Mapping with key and inputs.
            prepare() computes the key from the mapping returned by
            [inputs()](extraction_cache.py). Extraction saves this information
            as [CodeBlock.extraction](blocks.py).
            None means the inputs could not be identified. This information
            can remain present when an unusable cache location disables saving.
        key (str, optional): Hexadecimal digest used to name the cache record.
            None disables cache reading and publication for this contribution.
            Forced extraction keeps a known key so fresh results can be saved.
        reused (bool): True when prepare() loaded validated cached resources;
            False for fresh callback output, the default.
    """
    sources: list[Resource]
    provenance: dict[str, Any] | None
    key: str | None
    reused: bool = False


class SourceCache:
    """Load previously split source contents and save fresh contents after extraction.

    Use [prepare()](extraction_cache.py) to obtain a [Contribution](extraction_cache.py),
    then write its sources and any required project and block-information files.
    Call [publish()](extraction_cache.py) after those writes succeed. Neither
    method assembles preceding blocks' source files or checks an example.

    The root attribute is the resolved build directory. The directory attribute
    names root/.rst_pipeline/extraction. The force attribute bypasses loading
    stored contents while allowing fresh contents to be saved.
    """

    def __init__(self, build_dir: str | Path, force: bool = False) -> None:
        """Locate the extraction cache without creating its directory.

        Args:
            build_dir (str | Path): Build root. Relative paths are resolved from
                the caller's current working directory, following symbolic links.
            force (bool): If True, prepare() obtains fresh source contents instead
                of reading cache records. Successful fresh contents can still be
                published. Defaults to False.

        Path-resolution errors propagate. The constructor reads no cache records.
        """
        self.root = Path(build_dir).resolve()
        self.directory = self.root / STATE_DIRECTORY / "extraction"
        self.force = force

    def _safe_directory(self) -> bool:
        """Return whether the resolved cache directory is at or below root.

        Returns False for an outside path or an OSError, ValueError, or RuntimeError
        during resolution. This check follows symbolic links and creates no files.
        """
        try:
            return self.directory.resolve().is_relative_to(self.root)
        except (OSError, ValueError, RuntimeError):
            return False

    def prepare(self, block: blocks.CodeBlock,
                expand: Callable[[], list[Resource]],
                env: Mapping[str, str] | None = None) -> Contribution:
        """Obtain one block's source contents from a valid record or an expansion
        callback.

        The method collects [inputs()](extraction_cache.py) and hashes their
        sorted JSON representation to compute the cache key.

        Args:
            block (blocks.CodeBlock): [Splitting inputs](blocks.py).
            expand (Callable[[], list[Resource]]): No-argument function that splits
                this block and returns its ordered [Resource objects](resource.py).
                It is called when the cache is bypassed or cannot be reused.
            env (Mapping[str, str], optional): Environment used to identify gnatchop.
                None uses the current process environment. The caller must arrange for
                expand() to use the same tool environment and keep it usable for the
                entire prepare() call.

        Returns:
            Contribution: Cached resources with reused=True when a readable record
            in format version 1 matches the computed inputs and key and has valid
            source entries.
            Each entry needs a basename ending in .adb, .ads, .c, or .h, text
            contents, and a `content_hash` matching the hash of that text.
            A cache miss returns the supplied callback output with reused=False.
            The caller validates and writes fresh output.

            Missing records, unavailable input information, and force=True all
            use the callback. A cache directory outside the resolved root
            disables cache reading and publication, but preserves computed
            provenance when known. If reading or validation raises OSError,
            TypeError, ValueError, or RecursionError, this method reports a
            warning and calls expand().

        Note:
            This method writes neither extracted files nor cache records. It can
            probe gnatchop while collecting inputs, even when force is True. Errors
            from expand() or from input collection outside its handled cases
            propagate. Publish fresh output separately after extraction succeeds.
        """
        identity = inputs(block, env=env) if env is not None else inputs(block)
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
                                source.get("content_hash") != _digest(content)):
                            raise ValueError("Invalid cached source content")
                        sources.append(Resource(name, [content]))
                    return Contribution(sources, provenance, key, reused=True)
            except (OSError, TypeError, ValueError, RecursionError) as error:
                fmt_utils.warning(str(path), "Rebuilding damaged extraction cache: " + str(error))
        return Contribution(expand(), provenance, key)

    def publish(self, contribution: Contribution) -> None:
        """Try to save a fresh contribution after the caller's extraction writes succeed.

        Args:
            contribution (Contribution): [Prepared source contents](extraction_cache.py)
                whose sources and required project/block-information files have
                already been written successfully. An inactive predecessor may
                supply sources without emitting an occurrence record.

        Returns:
            None: A reused contribution or one without a key needs no write. For a
            fresh contribution, the method requires a key of 128 lowercase hexadecimal
            characters that matches both the recorded key and the digest of the
            recorded inputs. It writes format version 1 with ordered source names,
            text, and content_hash digests to a temporary file, then replaces the
            cache record.

        Note:
            The method does not independently verify extraction output. It catches
            OSError, KeyError, TypeError, and ValueError during validation or saving
            and reports a warning; those failures do not reject written examples.
            OSError while removing a pending temporary file also produces a warning.
            Other errors can propagate. No success flag is returned. Later extraction
            cleanup or selection-writing failures do not undo a cache record that
            this method has already written.
        """
        if contribution.key is None or contribution.reused:
            return
        temporary: str | None = None
        try:
            if not self._safe_directory():
                raise ValueError("Extraction cache escapes the build directory")
            if not contribution.sources or contribution.provenance is None:
                raise ValueError("Incomplete extracted source contribution")
            if (len(contribution.key) != 128 or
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
                             "content_hash": _digest(source.content)}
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
