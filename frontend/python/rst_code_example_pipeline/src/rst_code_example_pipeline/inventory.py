"""Track source documents, extracted records, and checking results within a build root.

[Inventory](inventory.py) loads source descriptions from the authoritative
[Catalog](catalog.py), or from legacy inventory.json before a catalog exists.
It saves changes to the sources in its snapshot without replacing unrelated
sources. Entries identify the original document bytes, current block records,
and whether full extraction succeeded. Incomplete entries can retain earlier
source/path relationships for cleanup without treating them as current records.

[check_code_block.check_block()](check_code_block.py) uses [CheckSession](inventory.py)
to load and save full checking results. The session binds publication to the
record captured before checking. [record_check()](inventory.py) remains a
summary-only helper for callers using standalone result JSON. Summaries describe
outcomes; [cache.can_reuse()](cache.py) decides compatibility with current inputs.
The optional source-checkout [architecture](../../ARCHITECTURE.md#tracking-sources-across-extractions)
explains catalog transactions and the JSON files exported for existing tools.
"""

from __future__ import annotations

import copy
import hashlib
import json
import math
import os
from pathlib import Path
import shutil
from typing import Any, Callable, TypeVar

from . import blocks
from . import checks
from . import catalog
from . import constants
from . import fmt_utils
from . import identities
from .extraction_cache import STATE_DIRECTORY


_T = TypeVar("_T")


def digest(data: bytes) -> str:
    """Hash the supplied bytes as 128 lowercase hexadecimal characters."""
    return hashlib.sha512(data).hexdigest()


def fingerprint(value: Any) -> str:
    """Return a digest of value serialized as sorted-key JSON and UTF-8 bytes.

    The caller supplies JSON-compatible data. [digest()](inventory.py) hashes
    the serialized bytes; this function writes nothing. Serialization and
    encoding errors propagate.
    """
    return digest(json.dumps(value, sort_keys=True).encode("utf-8"))


def _is_digest(value: Any) -> bool:
    """Return whether value has the inventory's hash format.

    This checks the 128-character form without hashing or comparing data.
    [digest()](inventory.py) computes this form from bytes.
    """
    return (isinstance(value, str) and len(value) == 128 and
            all(character in "0123456789abcdef" for character in value))


def _is_timestamp(value: Any) -> bool:
    """Return whether value is an accepted saved checking time.

    An accepted value is a finite, nonnegative int or float other than bool.
    Saved [BlockCheck timestamps](checks.py) use seconds since the Unix epoch.
    This predicate does not compare the time with the current clock.
    """
    if not isinstance(value, (int, float)) or isinstance(value, bool):
        return False
    try:
        return value >= 0 and math.isfinite(value)
    except OverflowError:
        return False


def record_fingerprint(block: dict[str, Any], files: dict[str, str]) -> str:
    """Identify a saved extraction's declarations and file contents.

    Args:
        block (dict[str, Any]): Saved [CodeBlock fields](blocks.py).
        files (dict[str, str]): Filenames mapped to digests of their bytes,
            captured by [Inventory.record()](inventory.py).

    The function returns [fingerprint()](inventory.py) of the declarations and
    file mapping, excluding source path, source line range, active state,
    the four derived local and accumulated digests, and extraction provenance.
    It reads no files and does not include current tool versions or authorize
    checking-result reuse. Serialization errors propagate.
    """
    declarations = {key: value for key, value in block.items()
                    if key not in {"rst_file", "line_start", "line_end", "active",
                                   "extraction", "text_hash", "text_hash_short",
                                   "accumulated_text_hash", "accumulated_text_hash_short"}}
    return fingerprint({"declarations": declarations, "files": files})


def project_fingerprints(records: dict[str, Any]) -> dict[str, str]:
    """Return project names mapped to digests of their saved examples.

    records maps block-info paths to rows containing block and fingerprint.
    For each project in block, the function sorts pairs of record path
    and record fingerprint, then
    hashes that list with [fingerprint()](inventory.py). Missing fields,
    incompatible values, or serialization errors propagate. No files are read.
    """
    projects: dict[str, list[list[str]]] = {}
    for reference, record in records.items():
        block = record["block"]
        projects.setdefault(block["project"], []).append(
            [reference, record["fingerprint"]])
    return {project: fingerprint(sorted(values))
            for project, values in sorted(projects.items())}


def _validate_owned_record(source: str, reference: Any, record: Any) -> None:
    """Check the fields that associate a saved path with a source and project.

    source is the expected normalized absolute source filename. reference must
    be a relative path such as ``projects/Hello/abc/block_info.json``. Components
    must be separated by single forward slashes, with no ``.`` or ``..`` component
    and no trailing slash. record must supply a block mapping
    with the matching normalized rst_file, a nonempty project matching the
    path's project directory, integer diagnostic line bounds with end greater
    than start, a 32-character lowercase hexadecimal
    `accumulated_text_hash_short`, and a 128-character lowercase hexadecimal
    `accumulated_text_hash`. Only declared [CodeBlock fields](blocks.py) and
    the documented record fields are accepted.

    Invalid fields raise ValueError. This function reads no saved metadata or
    output files and checks neither text nor checking summaries. Errors while
    normalizing the source path can also propagate.
    """
    if (not isinstance(reference, str) or Path(reference).is_absolute() or
            Path(reference).as_posix() != reference or
            len(Path(reference).parts) < 4 or Path(reference).parts[0] != "projects" or
            ".." in Path(reference).parts or
            Path(reference).name != constants.BLOCK_INFO_FILENAME or
            not isinstance(record, dict) or not isinstance(record.get("block"), dict) or
            record.keys() - {"block", "metadata_hash", "text_hash", "files",
                             "fingerprint", "check"}):
        raise ValueError("Invalid inventoried record: " + str(reference))
    owner = record["block"]
    if (owner.keys() - (blocks.CodeBlock.__init__.__annotations__.keys() - {"return"}) or
            not isinstance(owner.get("rst_file"), str) or
            identities.source_path(owner["rst_file"]) != source or
            not isinstance(owner.get("project"), str) or not owner["project"] or
            type(owner.get("line_start")) is not int or
            type(owner.get("line_end")) is not int or
            owner["line_end"] <= owner["line_start"] or
            Path(reference).parent.parent !=
            Path("projects/" + owner["project"].replace(".", "/")) or
            not isinstance(owner.get("accumulated_text_hash_short"), str) or
            len(owner["accumulated_text_hash_short"]) != 32 or
            any(c not in "0123456789abcdef" for c in owner["accumulated_text_hash_short"]) or
            not isinstance(owner.get("accumulated_text_hash"), str) or
            len(owner["accumulated_text_hash"]) != 128 or
            any(c not in "0123456789abcdef" for c in owner["accumulated_text_hash"])):
        raise ValueError("Invalid inventoried block identity: " + reference)


def _generated_sources(record: dict[str, Any]) -> dict[str, str] | None:
    """Return file digests that the inventory verified when capturing a record."""
    block = record["block"]
    snapshot = block.get("effective_sources")
    if not isinstance(snapshot, dict) or not snapshot:
        return None
    if "text" in block:
        # Legacy public metadata alone cannot attest to the generated bytes.
        files = record.get("files", {})
        if any(files.get(name) != value for name, value in snapshot.items()):
            return None
    return snapshot


def _ownership_records(records: dict[str, Any]) -> dict[str, Any]:
    """Copy only the fields needed to recognize earlier output during cleanup.

    records maps saved block-info paths to rows with a block mapping. The
    returned rows retain rst_file, project, both accumulated hash fields,
    and the diagnostic line bounds, using None for missing block fields.
    `accumulated_text_hash_short` supplies the public directory name.
    Cleanup compares both accumulated values when it verifies ownership.
    This function copies the fields as supplied. Malformed input can raise
    errors.
    """
    owners = {}
    for reference, record in records.items():
        owner = {name: record["block"].get(name)
                 for name in ("rst_file", "project", "line_start", "line_end",
                              "accumulated_text_hash", "accumulated_text_hash_short")}
        snapshot = _generated_sources(record)
        if snapshot:
            owner["effective_sources"] = snapshot
        owners[reference] = {"block": owner}
    return owners


def validate_sources(sources: Any) -> dict[str, Any]:
    """Validate stored source entries and return the same mapping unchanged.

    sources must be a dictionary keyed by absolute source filenames. Each
    entry must supply source_hash (a [digest](inventory.py), or None for an incomplete
    source), a Boolean complete flag, records, and projects. A complete source
    requires a digest. [Current records](inventory.py) must associate each path
    with the same source and project, provide consistent parsed-text and
    extraction fingerprints, and use basename-to-digest file mappings. The
    projects mapping must equal [project_fingerprints()](inventory.py).

    An optional check summary requires a Boolean status_ok and an accepted
    [timestamp](inventory.py). Its fingerprint can be None or a digest. An
    optional last_successful mapping must supply the same time/fingerprint
    forms. These fields describe saved outcomes, not checking-cache validity.

    Optional retained_records defaults to an empty mapping. Its rows contain
    the source, project, accumulated digest pair, and diagnostic line range checked by
    [_validate_owned_record()](inventory.py), without current text or checking
    evidence. Nonempty retained records require an incomplete source and paths
    disjoint from current records.

    Invalid fields raise ValueError; CodeBlock construction, path normalization,
    and serialization errors can also propagate. Validation reads no document,
    metadata, or output contents. It does not normalize entry keys or establish
    that physical files still match the recorded digests.
    """
    if not isinstance(sources, dict):
        raise ValueError("Invalid source inventory mapping")
    for source, entry in sources.items():
        if (not isinstance(source, str) or not Path(source).is_absolute() or
                not isinstance(entry, dict) or "source_hash" not in entry or
                type(entry.get("complete")) is not bool or
                (entry.get("source_hash") is not None and not _is_digest(entry["source_hash"])) or
                (entry["complete"] and not _is_digest(entry.get("source_hash"))) or
                not isinstance(entry.get("records"), dict) or
                not isinstance(entry.get("retained_records", {}), dict) or
                (entry["complete"] and bool(entry.get("retained_records"))) or
                bool(set(entry["records"]) & set(entry.get("retained_records", {})))):
            raise ValueError("Invalid source inventory entry: " + str(source))
        warnings = entry.get("parser_warnings", [])
        if not isinstance(warnings, list) or not all(isinstance(message, str) for message in warnings):
            raise ValueError("Invalid parser warnings: " + source)
        for reference, record in entry.get("retained_records", {}).items():
            _validate_owned_record(source, reference, record)
        for reference, record in entry["records"].items():
            _validate_owned_record(source, reference, record)
            if (not _is_digest(record.get("metadata_hash")) or
                    not _is_digest(record.get("text_hash")) or
                    not isinstance(record.get("files"), dict)):
                raise ValueError("Invalid inventoried record: " + str(reference))
            block = blocks.CodeBlock(**record["block"])
            if (not isinstance(block.text, str) or
                    hashlib.sha512(block.text.encode("utf-8")).hexdigest() != record["text_hash"] or
                    any(not isinstance(name, str) or Path(name).name != name or
                        not _is_digest(value) for name, value in record["files"].items()) or
                    record_fingerprint(record["block"], record["files"]) !=
                    record.get("fingerprint")):
                raise ValueError("Invalid inventoried block identity: " + reference)
            outcome = record.get("check")
            if outcome is not None:
                if not isinstance(outcome, dict):
                    raise ValueError("Invalid inventoried check: " + reference)
                for result in (outcome, outcome.get("last_successful")):
                    if result is None:
                        continue
                    timestamp = result.get("timestamp") if isinstance(result, dict) else None
                    if (not isinstance(result, dict) or
                            (result.get("fingerprint") is not None and
                             not _is_digest(result["fingerprint"])) or
                            not _is_timestamp(timestamp)):
                        raise ValueError("Invalid inventoried check time: " + reference)
                if type(outcome.get("status_ok")) is not bool:
                    raise ValueError("Invalid inventoried check status: " + reference)
        if entry.get("projects") != project_fingerprints(entry["records"]):
            raise ValueError("Invalid inventoried project fingerprints: " + source)
    return sources


def _inventory_path(root: Path) -> Path:
    """Validate the state location below root and return its inventory file path.

    root is the resolved build directory. Missing .rst_pipeline or inventory
    is allowed. An existing .rst_pipeline must resolve to a directory, and an
    existing inventory.json must resolve to a regular file within root.
    Inaccessible, dangling, or looping paths, an invalid file type, or an
    inventory path resolving outside root raise ValueError. This function
    creates nothing and does not validate file contents.
    """
    directory = root / STATE_DIRECTORY
    path = directory / "inventory.json"
    try:
        try:
            directory.lstat()
        except FileNotFoundError:
            pass
        else:
            directory.stat()
            if not directory.is_dir():
                raise ValueError("Source inventory directory is not a directory")
        if not path.resolve().is_relative_to(root):
            raise ValueError("Source inventory escapes the build directory")
        if os.path.lexists(path):
            path.stat()
            if not path.is_file():
                raise ValueError("Source inventory is not a regular file")
    except (OSError, RuntimeError) as error:
        raise ValueError("Source inventory path is unavailable: " + str(path)) from error
    return path


class Inventory:
    """Load and update source descriptions for one resolved build root.

    The root attribute identifies that directory. catalog and catalog_path identify
    its [Catalog](catalog.py); path names the inventory.json file exported below
    .rst_pipeline. sources is a mutable snapshot keyed by normalized absolute source
    filenames. Each entry describes original-byte identity, completeness, current
    records, and per-project fingerprints. Incomplete entries may also retain only
    the fields needed to recognize earlier output during cleanup.

    Optional source-level extraction information from
    [source_provenance()](extraction_cache.py) identifies the implementation,
    configuration, and Python cache tag, including for sources that emitted no block.
    Incremental selection compares this information before retaining a source.

    [replace_source()](inventory.py) captures extraction output and saves one source;
    [selected_sources()](inventory.py) constructs descriptions for a command selection.
    [save()](inventory.py) submits changes relative to the loaded snapshot with source
    generation and summary checks. Occurrence writes, database commits, JSON exports,
    and selection writes are distinct operations. A failure does not roll them all back.
    """

    def __init__(self, build_dir: str | Path,
                 source_names: list[str] | None = None) -> None:
        """Load source descriptions without creating state or writing exports.

        Args:
            build_dir (str | Path): Build root containing extracted projects and
                optional .rst_pipeline state. Relative paths use the caller's cwd.
            source_names (list[str], optional): Source filenames to load, normalized
                with [identities.source_path()](identities.py). None loads all current
                sources; an empty list loads no source payloads. Unknown names are
                omitted.

        The constructor resolves build_dir, guards the inventory.json location with
        [_inventory_path()](inventory.py), and opens [Catalog](catalog.py). If a catalog
        exists, only its requested source payloads and generations are loaded and
        validated; inventory.json contents are ignored. Without a catalog, any existing
        inventory.json must have integer schema 1 and entries accepted by
        [validate_sources()](inventory.py). That legacy file is validated in full before
        filtering the requested names.

        Missing state yields an empty snapshot. Invalid paths, schema, or entries raise
        ValueError or its [CatalogError](catalog.py) subclass. Reading and
        path-resolution errors can propagate. The requested scope determines which
        sources are loaded and reloaded. Callers can still explicitly add changes for
        other sources to the sources mapping.
        """
        self.root = Path(build_dir).resolve()
        self.path = _inventory_path(self.root)
        self.catalog = catalog.Catalog(self.root)
        self.catalog_path = self.catalog.path
        self._scope = ([identities.source_path(name) for name in source_names]
                       if source_names is not None else None)
        self._legacy_all: dict[str, Any] = {}
        self._generations: dict[str, int] = {}
        if self.catalog.exists:
            self.sources, self._generations = self.catalog.sources(self._scope)
            validate_sources(self.sources)
        else:
            if os.path.lexists(self.path):
                try:
                    data = json.loads(self.path.read_text())
                    if (not isinstance(data, dict) or type(data.get("schema")) is not int or
                            data["schema"] != 1):
                        raise ValueError("Unsupported source inventory schema")
                    self._legacy_all = validate_sources(data.get("sources"))
                except (TypeError, ValueError, RecursionError) as error:
                    raise ValueError("Invalid source inventory: " + str(self.path)) from error
            self.sources = copy.deepcopy({source: entry for source, entry in self._legacy_all.items()
                                          if self._scope is None or source in self._scope})
        self._baseline = copy.deepcopy(self.sources)

    def source_names(self) -> list[str]:
        """Return all known source keys without loading every catalog source payload.

        An existing catalog supplies its current source names, including names outside
        this object's loaded scope. Without one, the method returns keys from the legacy
        inventory loaded at construction. It writes nothing; catalog errors propagate.
        """
        return self.catalog.source_names() if self.catalog.exists else list(self._legacy_all)

    def _migration(self, excluded: set[str] | None = None) -> tuple[dict[str, Any], dict[str, Any], dict[str, str]]:
        """Collect initial source entries, raw checking results, and discovery errors.

        excluded is a set of normalized source names whose newly replaced output must
        not be imported as older output. The method begins with all validated legacy
        inventory entries. It then scans projects recursively for block_info.json files,
        skipping paths already recorded as current or retained, known sources, and
        excluded sources. It captures readable records for unknown sources as incomplete
        entries with an unknown original-byte digest. If normal capture raises OSError,
        the method attempts to retain readable metadata and hash extracted source and
        project files beside it. Individual files that raise OSError when read can be
        absent from the files digest mapping while the block record is retained. This
        fallback does not read the original document or make its source entry complete.

        Handled OSError, ValueError, TypeError, and RecursionError while reading unknown
        records become path-to-message discovery errors. For current records, a result
        JSON beside metadata is imported only if the metadata digest still matches and
        [catalog.validate_result()](catalog.py) accepts the payload. Invalid result
        files produce warnings and are omitted. Missing timestamps are not synthesized.

        The returned tuple contains sources, reference-to-raw-result mappings, and
        reference-to-error-message mappings. The method creates no catalog and writes no
        exports. Validation, scanning, and other errors outside its handlers propagate.
        """
        sources = copy.deepcopy(self._legacy_all)
        unknown: dict[str, Any] = {}
        errors: dict[str, str] = {}
        known_references = {str((self.root / reference).resolve())
                            for entry in sources.values()
                            for reference in {**entry["records"], **entry.get("retained_records", {})}}
        for path in sorted((self.root / "projects").rglob(constants.BLOCK_INFO_FILENAME)):
            if str(path.resolve()) in known_references:
                continue
            reference = path.relative_to(self.root).as_posix()
            try:
                block = blocks.CodeBlock.from_json_file(str(path))
                if (block is None or not isinstance(block.rst_file, str) or not block.project):
                    raise ValueError("Legacy block has no source or project")
                source = identities.source_path(str(self.root / block.rst_file))
                if source in sources or source in (excluded or set()):
                    continue
                try:
                    record = self.record(reference, source)
                except OSError:
                    payload = {**vars(block), "rst_file": source}
                    names = set(block.source_files) | set(block.effective_sources or {})
                    names.update(item.name for item in path.parent.iterdir()
                                 if item.is_file() and item.suffix in {".adb", ".ads", ".c", ".h", ".gpr", ".adc"})
                    files = {}
                    for name in names:
                        if Path(name).name != name:
                            raise ValueError("Invalid legacy source filename: " + name)
                        try:
                            files[name] = digest((path.parent / name).read_bytes())
                        except OSError:
                            pass
                    record = {"block": payload, "metadata_hash": digest(path.read_bytes()),
                              "text_hash": hashlib.sha512(block.text.encode("utf-8")).hexdigest(), "files": files,
                              "fingerprint": record_fingerprint(payload, files), "check": None}
                validate_sources({source: {"source_hash": None, "complete": False,
                                           "records": {reference: record},
                                           "projects": project_fingerprints({reference: record})}})
                entry = unknown.setdefault(source, {"source_hash": None, "complete": False,
                                                    "records": {}, "projects": {}})
                entry["records"][reference] = record
            except (OSError, ValueError, TypeError, RecursionError) as error:
                errors[reference] = str(error)
        for entry in unknown.values():
            entry["projects"] = project_fingerprints(entry["records"])
        sources.update(unknown)
        validate_sources(sources)
        results: dict[str, Any] = {}
        for entry in sources.values():
            for reference, record in entry["records"].items():
                path = (self.root / reference).resolve()
                try:
                    if digest(path.read_bytes()) != record["metadata_hash"]:
                        continue
                    saved = path.parent / constants.BLOCK_CHECKS_FILENAME
                    if not saved.is_file():
                        continue
                    results[reference] = catalog.validate_result(json.loads(saved.read_text()))
                except (OSError, ValueError, TypeError, RecursionError) as error:
                    fmt_utils.warning(reference, "Legacy checking evidence was not imported: " + str(error))
        return sources, results, errors

    def adopt_legacy(self) -> None:
        """Initialize a missing catalog when legacy discovery finds records or errors.

        An existing catalog makes the method return None without scanning. Otherwise,
        [_migration()](inventory.py) supplies initial state. The method calls
        [Catalog.initialize()](catalog.py) only when at least one current record or
        discovery error exists; cleanup-only rows or an empty record set alone do not
        create a catalog. Successful initialization reloads this object's source scope
        and baseline. The method returns None. Initialization or export errors propagate;
        an export error can occur after the new catalog has committed.
        """
        if self.catalog.exists:
            return
        sources, results, errors = self._migration()
        if any(entry["records"] for entry in sources.values()) or errors:
            self.catalog.initialize(sources, results, errors)
            self.sources, self._generations = self.catalog.sources(self._scope)
            self._baseline = copy.deepcopy(self.sources)

    def save(self) -> None:
        """Save changes to source entries relative to this object's loaded baseline.

        The method delegates to [_save()](inventory.py), which validates sources and
        submits changed or removed entries to [Catalog.apply()](catalog.py). Unrelated
        source entries remain in the catalog. A concurrent change to a requested source
        generation or an independently changed summary raises [ConflictError](catalog.py).
        Successful saves reload this object's source scope and baseline, then return None.
        An unchanged snapshot with an existing catalog needs no write.

        A first save can import older records through [_migration()](inventory.py).
        The catalog transaction commits before inventory.json is exported. Validation,
        conflict, storage, and export errors propagate; an export error does not undo the
        commit. The method neither saves occurrence files nor writes a command selection.
        """
        self._save()

    def _save(self, reconcile_source: str | None = None,
              reconcile: Callable[[], None] | None = None) -> None:
        """Save source changes, with optional guarded cleanup before database commit.

        reconcile_source forces that normalized source key into the requested changes,
        even when its entry equals the baseline. reconcile is an optional no-argument
        callback. [Catalog.apply()](catalog.py) runs it after all requested source and
        summary comparisons succeed, while holding the writer lock and transaction.
        A callback exception prevents that transaction from committing, but cannot undo
        filesystem changes the callback already made.

        The method computes deltas against _baseline, including removed keys. A missing
        catalog is initialized from [_migration()](inventory.py), excluding newly replaced
        sources. This initial database can remain even if the later requested transaction
        fails. On success the method reloads the configured source scope and baseline and
        returns None. Validation, callback, conflict, storage, and export errors propagate.
        """
        validate_sources(self.sources)
        changes = {source: copy.deepcopy(self.sources.get(source))
                   for source in self.sources.keys() | self._baseline.keys()
                   if self.sources.get(source) != self._baseline.get(source)}
        if reconcile_source is not None:
            changes[reconcile_source] = copy.deepcopy(self.sources.get(reconcile_source))
        if not changes and self.catalog.exists:
            return
        if self.catalog.exists:
            initial, results, errors = {}, {}, {}
        else:
            initial, results, errors = self._migration(set(changes) - set(self._baseline))
        self.catalog.apply(changes, self._baseline, self._generations,
                           initial, results, errors, before_commit=reconcile)
        self.sources, self._generations = self.catalog.sources(self._scope)
        self._baseline = copy.deepcopy(self.sources)

    def record(self, reference: str, source: str) -> dict[str, Any]:
        """Capture one saved block description and the digests of its output files.

        Args:
            reference (str): Block-info path relative to root, resolved inside it.
            source (str): Expected normalized absolute source filename.

        Returns:
            dict: A record mapping with a nested block mapping containing the
            copied [CodeBlock fields](blocks.py), including normalized rst_file.
            Alongside block, `metadata_hash` is the [hash](inventory.py) of
            the actual block-info bytes. `text_hash` is recomputed from the
            parsed text's UTF-8 bytes using the [CodeBlock.text_hash](blocks.py)
            convention. The remaining fields are `files`, which maps filenames
            to hashes, `fingerprint` (the [record fingerprint](inventory.py)),
            and `check`, which starts as None.
            Existing checking files do not create a summary.

        The block's saved source must match source. File digests cover its recorded
        effective_sources (or source_files when that mapping is empty), plus
        regular files beside the metadata ending in .adb, .ads, .c, .h, .gpr, or .adc.
        The method writes nothing. An outside-root metadata path or missing or
        source-mismatched block raises ValueError. Loading, copying, file-reading,
        and snapshot errors also propagate. The method does not independently
        validate every block field before using it.
        """
        path = (self.root / reference).resolve()
        if not path.is_relative_to(self.root):
            raise ValueError("Inventory record escapes the build directory: " + reference)
        block = blocks.CodeBlock.from_json_file(str(path))
        if (block is None or not isinstance(block.rst_file, str) or
                identities.source_path(str(self.root / block.rst_file)) != source):
            raise ValueError("Inventory record source does not match: " + reference)
        names = set(block.effective_sources or block.source_files)
        names.update(p.name for p in path.parent.iterdir()
                     if p.is_file() and p.suffix in {".adb", ".ads", ".c", ".h", ".gpr", ".adc"})
        files = identities.source_snapshot(path.parent, names)
        payload = copy.deepcopy(vars(block))
        payload["rst_file"] = source
        return {"block": payload, "metadata_hash": digest(path.read_bytes()),
                "text_hash": hashlib.sha512(block.text.encode("utf-8")).hexdigest(), "files": files,
                "fingerprint": record_fingerprint(payload, files), "check": None}

    def _legacy_records(self, source: str) -> dict[str, Any]:
        """Find readable older block records for cleanup when no catalog exists.

        source is the normalized absolute source filename. An existing catalog makes
        the method return an empty mapping without scanning. Otherwise, it searches
        projects recursively for block_info.json, matches that source, and validates
        the path, saved project, accumulated digest pair, and diagnostic line
        range. It returns relative
        path-to-block rows, skipping records that raise OSError or ValueError. Other
        errors propagate. The method writes nothing and captures no current file or
        checking evidence. This source-specific cleanup search differs from the initial
        catalog discovery performed by [_migration()](inventory.py).
        """
        records = {}
        if self.catalog.exists:
            return records
        for path in (self.root / "projects").rglob(constants.BLOCK_INFO_FILENAME):
            try:
                block = blocks.CodeBlock.from_json_file(str(path))
                if (block is not None and isinstance(block.rst_file, str) and
                        identities.source_path(str(self.root / block.rst_file)) == source):
                    reference = path.relative_to(self.root).as_posix()
                    record = {"block": {**vars(block), "rst_file": source}}
                    _validate_owned_record(source, reference, record)
                    records[reference] = record
            except (OSError, ValueError):
                continue
        return records

    def replace_source(self, source: str, source_digest: str,
                       references: list[str], complete: bool,
                       partial: bool = False,
                       extraction: dict[str, Any] | None = None,
                       current_references: set[str] | None = None,
                       preserved: set[str] | None = None,
                       parser_warnings: list[str] | None = None) -> None:
        """Capture one source's output, reconcile older paths, and save its entry.

        Args:
            source (str): Source filename, normalized as the entry key.
            source_digest (str): Digest of the original input-file bytes.
            references (list[str]): Current block-info paths to capture, including
                newly emitted examples and verified existing unselected examples.
                Paths are relative to root, resolved inside it, and deduplicated.
            complete (bool): Whether full extraction succeeded. Targeted and failed runs
                supply False. The caller also supplies True when full extraction
                succeeds for a source without supported blocks.
            partial (bool): Publish a selection rather than a complete source.
                Defaults to False for full reconciliation.
            current_references (set[str], optional): Complete-example paths evaluated
                from every block in the selected projects. During a partial update,
                these paths protect current unselected output while absent earlier
                paths are removed. The caller must first prepare the full projects
                successfully. None preserves all earlier paths for API callers that
                have no complete current set. This set is not stored in the catalog.
            preserved (set[str], optional): Paths whose existing output must remain
                after a collision or outside a targeted update. Earlier rows remain available
                only for later cleanup. Supply an incomplete source for these rows.
            extraction (dict[str, Any], optional): Source-level implementation and
                configuration information from
                [source_provenance()](extraction_cache.py). It also describes extraction
                that emitted no blocks. None omits the field; a supplied value is stored
                without separate validation.

        The method uses [record()](inventory.py) to capture these current records. At the same
        path, an earlier check summary survives only when both the record fingerprint
        and block.extraction provenance match. Unrelated source entries remain
        unchanged.

        A partial update can retain earlier current rows when the original source digest
        matches and their actual metadata bytes still match the recorded digest. It does
        not reread those rows' source files. Unreadable or unverified metadata is
        excluded without deleting that output. Earlier paths protected by
        current_references or preserved remain available with source, project,
        accumulated digests, and diagnostic lines for later cleanup. This does not promote
        their rows to current records.

        For a full update, [_prune_records()](inventory.py) checks each obsolete path
        against its actual saved source, project, and accumulated digests before its directory
        is removed. Diagnostic line numbers do not determine which output is removed.
        The method preserves directories whose metadata identifies a different source,
        project, or accumulated digest. It also preserves paths resolving to a newly captured
        record. If an obsolete directory exists but its metadata cannot be loaded, the
        method fails instead of dropping that relationship. Reconciliation includes
        projects removed or renamed in the input. A full replacement omits the
        retained-record mapping unless preserved paths require earlier rows to
        remain available for later cleanup.

        The method installs the new entry in memory. A partial update without
        current_references calls [save()](inventory.py) without pruning. Other updates call
        [_save()](inventory.py). When there are earlier records, cleanup runs after
        all requested source and summary comparisons succeed, before database commit.
        A conflict before the callback leaves those directories untouched. This guard
        does not cover output already changed by extraction before this method was called.

        If cleanup fails, the callback restores the previous in-memory entry. With no
        previous entry but older records, it instead retains incomplete cleanup rows. If
        that failure derives from Exception, the method attempts a separate save of
        those rows before re-raising; other BaseException failures propagate without
        that recovery save. Removed directories are not restored. Other validation,
        capture, conflict, storage, and export errors also propagate; a failed save can
        leave a changed in-memory snapshot, and an export error can follow a database
        commit. The method returns None on success.
        """
        source = identities.source_path(source)
        previous = self.sources.get(source)
        old_records = ({**previous.get("retained_records", {}), **previous["records"]}
                       if previous is not None else self._legacy_records(source))
        normalized = []
        for reference in references:
            path = (self.root / reference).resolve()
            if not path.is_relative_to(self.root):
                raise ValueError("Inventory record escapes the build directory: " + reference)
            relative = path.relative_to(self.root).as_posix()
            if relative not in normalized:
                normalized.append(relative)
        records = {reference: self.record(reference, source) for reference in normalized}
        for reference, record in records.items():
            old = old_records.get(reference)
            if (old is not None and old.get("fingerprint") == record["fingerprint"] and
                    old["block"].get("extraction") == record["block"].get("extraction")):
                record["check"] = old.get("check")
        protected = set(preserved or ())
        if partial:
            protected.update(old_records if current_references is None else current_references)
        if partial and previous is not None and previous["source_hash"] == source_digest:
            retained = {}
            for reference, record in previous["records"].items():
                try:
                    path = (self.root / reference).resolve()
                    if (reference in protected and path.is_relative_to(self.root) and path.is_file() and
                            digest(path.read_bytes()) == record["metadata_hash"]):
                        retained[reference] = record
                except (OSError, ValueError, RuntimeError):
                    continue
            records = {**retained, **records}
        entry = {"source_hash": source_digest, "complete": complete,
                 "records": records, "projects": project_fingerprints(records)}
        if protected:
            retained_records = _ownership_records(
                {reference: record for reference, record in old_records.items()
                 if reference not in records and
                 reference in protected})
            if retained_records:
                entry["retained_records"] = retained_records
        if parser_warnings:
            entry["parser_warnings"] = parser_warnings
        if extraction is not None:
            entry["extraction"] = extraction
        legacy_cleanup_failed = False

        def reconcile() -> None:
            nonlocal legacy_cleanup_failed
            try:
                self._prune_records(source, old_records,
                                    {**records, **dict.fromkeys(protected)})
            except BaseException:
                if previous is None:
                    self.sources[source] = {
                        "source_hash": None, "complete": False, "records": {},
                        "projects": {}, "retained_records": _ownership_records(old_records)}
                    legacy_cleanup_failed = True
                else:
                    self.sources[source] = previous
                raise

        self.sources[source] = entry
        if partial and current_references is None:
            self.save()
        else:
            try:
                self._save(source, reconcile if old_records else None)
            except Exception:
                if legacy_cleanup_failed:
                    self.save()
                raise

    def _prune_records(self, source: str, old_records: dict[str, Any],
                       records: dict[str, Any]) -> None:
        """Remove obsolete directories that match recorded source and hashes.

        Args:
            source (str): Expected normalized absolute source filename.
            old_records (dict[str, Any]): Earlier current and retained records,
                mapped by relative block-info path. Their block fields describe
                the source, project, `accumulated_text_hash_short`, and
                `accumulated_text_hash`.
            records (dict[str, Any]): Current record paths to preserve, including
                resolved aliases of those paths.

        For each obsolete path, the helper resolves it inside root and loads the
        actual metadata. Source, project, and both accumulated hashes must match
        the earlier row. The comparison uses the metadata, so damaged source
        files can still belong to the earlier output.
        Diagnostic line ranges do not participate in this comparison. The
        helper warns and preserves directories whose metadata identifies a
        different source, project, or accumulated hash. It skips paths whose
        directories are already absent. An existing directory with unavailable
        metadata raises ValueError.

        The helper returns None after removing matching directories. It neither
        changes inventory entries nor saves state. Path, metadata-reading, and
        removal errors propagate, without restoring directories already removed.
        """
        retired = {}
        for reference, record in old_records.items():
            if reference in records:
                continue
            path = (self.root / reference).resolve()
            if not path.is_relative_to(self.root):
                raise ValueError("Obsolete inventory record escapes the build directory")
            if path.relative_to(self.root).as_posix() in records:
                continue
            current = blocks.CodeBlock.from_json_file(str(path))
            if current is None:
                if path.parent.exists():
                    raise ValueError("Obsolete owned record is unavailable: " + str(path))
                continue
            old = record["block"]
            if (isinstance(current.rst_file, str) and
                    identities.source_path(str(self.root / current.rst_file)) == source and
                    current.project == old["project"] and
                    current.accumulated_text_hash == old.get("accumulated_text_hash") and
                    current.accumulated_text_hash_short == old.get("accumulated_text_hash_short")):
                shutil.rmtree(path.parent)
                snapshot = _generated_sources(record)
                if snapshot:
                    retired.setdefault(path.parent.parent, []).append(snapshot)
            else:
                fmt_utils.warning(str(path.parent),
                                  f"Cleanup kept the example directory: {path.name} "
                                  "does not match the previous inventory entry")

        for project, snapshots in retired.items():
            latest = project / "latest"
            # Other example directories (or an active extraction) still own
            # this project's shared staging area. Preserve unknown files too.
            if (latest.is_symlink() or not latest.is_dir()
                    or any(child != latest and
                           (not child.is_dir() or child.is_symlink() or
                            child.name.startswith(".") or
                            (child / constants.BLOCK_INFO_FILENAME).exists() or
                            (len(child.name) == 32 and
                             all(c in "0123456789abcdef" for c in child.name)))
                           for child in project.iterdir())):
                continue
            children = list(latest.iterdir())
            if any(child.is_symlink() or not child.is_file() for child in children):
                continue
            if identities.source_snapshot(latest, {p.name for p in children}) in snapshots:
                shutil.rmtree(latest)

    def release_record(self, source: str, reference: str) -> None:
        """Retire a former owner's validated record before another source claims it.

        The extractor holds the build lock and has checked the current text of
        both in-scope documents. Mark this source incomplete until its regular
        extraction has reconciled the rest of its records.
        """
        entry = self.sources[source]
        owned = entry["records"] if reference in entry["records"] else entry["retained_records"]
        old = owned.pop(reference)
        entry["projects"] = project_fingerprints(entry["records"])
        entry["complete"] = False
        self._save(source, lambda: self._prune_records(
            source, {reference: old}, entry["records"]))

    def remove_source(self, source: str) -> None:
        """Remove one source's matching output and its catalog entry.

        source is normalized as the source key. The method combines its current and
        retained rows, or finds readable older output when there is no entry and no
        catalog. With neither an entry nor such output, it returns None without writing.
        It does not read the original source document or add it to a checking selection.

        The method first removes the in-memory entry, then calls [_save()](inventory.py)
        with a callback to [_prune_records()](inventory.py). The callback runs only after
        the requested source passes the catalog's concurrent-change checks. It removes
        obsolete directories only when their saved source, project, and both
        accumulated digests match;
        directories identifying a different block remain in place.

        If pruning raises OSError, ValueError, or TypeError, the method restores an entry
        in memory, attempts [invalidate_source()](inventory.py) to retain incomplete
        cleanup relationships, then re-raises. An invalidation error can replace that
        error. A catalog conflict before pruning does not trigger this recovery. Other
        errors propagate. On success the method returns None. Unrelated entries remain;
        removed directories are never restored, and an export error can follow a commit.
        """
        source = identities.source_path(source)
        previous = self.sources.get(source)
        owned = ({**previous.get("retained_records", {}), **previous["records"]}
                 if previous is not None else self._legacy_records(source))
        if previous is None and not owned:
            return
        cleanup_failed = False

        def reconcile() -> None:
            nonlocal cleanup_failed
            try:
                self._prune_records(source, owned, {})
            except (OSError, ValueError, TypeError):
                cleanup_failed = True
                raise

        self.sources.pop(source, None)
        try:
            self._save(source, reconcile)
        except (OSError, ValueError, TypeError):
            if cleanup_failed:
                self.sources[source] = (previous if previous is not None else {
                    "source_hash": None, "complete": False, "records": {},
                    "projects": {}, "retained_records": _ownership_records(owned)})
                self.invalidate_source(source)
            raise

    def invalidate_source(self, source: str) -> None:
        """Save an incomplete source entry with unknown identity and no current rows.

        source is normalized as the entry key. The method preserves only the fields
        needed to recognize earlier output from current and retained rows, or
        readable older records when no source entry exists. Repeated invalidation
        keeps those relationships available for later cleanup. It leaves physical
        output and unrelated source entries in place, calls [save()](inventory.py),
        and returns None. Lookup, validation, and persistence errors propagate;
        the in-memory entry may already have changed when saving fails.
        """
        source = identities.source_path(source)
        previous = self.sources.get(source)
        owned = ({**previous.get("retained_records", {}), **previous["records"]}
                 if previous is not None else self._legacy_records(source))
        entry = {"source_hash": None, "complete": False, "records": {}, "projects": {}}
        if owned:
            entry["retained_records"] = _ownership_records(owned)
        self.sources[source] = entry
        self.save()

    def selected_sources(self, selection: dict[str, list[str]]) -> dict[str, Any]:
        """Return source descriptions for a selection of saved record paths.

        selection maps source filenames to lists of block-info paths. The method
        normalizes the source names and resolves paths inside root. It deep-copies
        current inventory rows found by resolved path, or captures available output with
        [record()](inventory.py). A selected source is complete only if its
        persistent entry is complete and all that entry's current records are
        selected. Without a persistent entry, its digest is unknown and it is
        incomplete. Returned descriptions include project fingerprints and omit
        the retained-record field and its cleanup-only rows. Source-level
        extraction information is also omitted.

        For a source without a persistent entry, the method also saves the selected
        rows as a new incomplete entry and preserves other readable older paths
        for cleanup. If a source already has an entry, capturing a missing selected
        row does not add it to that entry. These two cases differ in whether later
        checks can update a matching persistent row.

        The returned mapping is accepted by [validate_sources()](inventory.py).
        This method does not write a selection file. Path, output-reading, copying,
        validation, and persistence errors propagate; new entries may already be
        installed in memory before saving fails.
        """
        selected = {}
        adopted = False
        for name, references in selection.items():
            source = identities.source_path(name)
            current = self.sources.get(source)
            records = {}
            for reference in references:
                path = (self.root / reference).resolve()
                if not path.is_relative_to(self.root):
                    raise ValueError("Selected inventory record escapes the build directory")
                relative = path.relative_to(self.root).as_posix()
                record = current["records"].get(relative) if current is not None else None
                records[relative] = (copy.deepcopy(record) if record is not None else
                                     self.record(relative, source))
            selected[source] = {
                "source_hash": current["source_hash"] if current is not None else None,
                "complete": bool(current is not None and current["complete"] and
                                 set(records) == set(current["records"])),
                "records": records, "projects": project_fingerprints(records)}
            if current is None:
                entry = copy.deepcopy(selected[source])
                retained_records = _ownership_records(
                    {reference: record for reference, record in self._legacy_records(source).items()
                     if reference not in records})
                if retained_records:
                    entry["retained_records"] = retained_records
                self.sources[source] = entry
                adopted = True
        validate_sources(selected)
        if adopted:
            self.save()
        return selected


def record_check(json_file: str, result: checks.BlockCheck,
                 current_fingerprint: str | None, reused: bool = False) -> None:
    """Update only the descriptive checking summary for a matching current record.

    Args:
        json_file (str): Complete path to the checked block-info file. Relative
            paths use the caller's current working directory.
        result (checks.BlockCheck): [Saved result](checks.py), retaining its
            original timestamp when reused.
        current_fingerprint (str, optional): Checking input identity supplied
            by the caller, or None when unavailable. result.fingerprint must
            equal this value.
        reused (bool): Read the stored raw result's timestamp to verify the
            time of a reused result. The catalog supplies it when present;
            otherwise block_checks.json does. Defaults to False.

    The function searches ancestor state directories. An existing catalog supplies
    the current record's source and limits the loaded inventory to that source.
    Without one, a legacy inventory.json supplies source entries. No inventory or
    no matching current row makes the function return None without writing; retained
    cleanup rows are not updated.
    Metadata bytes must match the inventory's metadata_hash, the supplied
    fingerprints must match, and result.status_ok must be Boolean; a mismatch
    raises ValueError. Inventory loading and saved-file reading errors propagate.

    A successful result records its timestamp and fingerprint in
    last_successful. A failed result can keep the preceding success as history.
    Reuse keeps the original result time. If the saved raw result lacks an accepted
    [timestamp](inventory.py), a previous summary is retained only when its
    fingerprint and status match; otherwise the summary is cleared. A loader's
    fallback current time does not become new checking evidence.

    Changed summaries are saved; identical summaries avoid writing. The function
    returns None. Validation or save errors propagate after the caller may already
    have written a standalone block_checks.json. This helper neither publishes the
    full raw result to the catalog nor decides reuse compatibility. The checking
    pipeline instead uses [CheckSession.save()](inventory.py) to commit the full
    result and summary together.
    """
    path = Path(json_file).resolve()
    for root in path.parents:
        if not os.path.lexists(root / STATE_DIRECTORY):
            continue
        store = catalog.Catalog(root)
        reference = path.relative_to(root).as_posix()
        token = store.token(reference) if store.exists else None
        if store.exists and token is None:
            return
        inventory = Inventory(root, source_names=[token["source"]] if token is not None else None)
        if not store.exists and not os.path.lexists(inventory.path):
            continue
        for entry in inventory.sources.values():
            record = entry["records"].get(reference)
            if record is None:
                continue
            if digest(path.read_bytes()) != record["metadata_hash"]:
                raise ValueError("Checked metadata does not match source inventory: " + str(path))
            if result.fingerprint != current_fingerprint or type(result.status_ok) is not bool:
                raise ValueError("Check result does not match current checking identity")
            previous = record.get("check")
            timestamp = result.timestamp
            if reused:
                saved = (store.result(reference) if store.exists else
                         json.loads((path.parent / constants.BLOCK_CHECKS_FILENAME).read_text()))
                timestamp = saved.get("timestamp") if isinstance(saved, dict) else None
                if (store.exists and isinstance(saved, dict) and
                        (saved.get("fingerprint") != result.fingerprint or
                         saved.get("status_ok") != result.status_ok)):
                    timestamp = None
                if not _is_timestamp(timestamp):
                    if (previous is not None and previous.get("fingerprint") == result.fingerprint and
                            previous["status_ok"] == result.status_ok):
                        return
                    if previous is not None:
                        record["check"] = None
                        inventory.save()
                    return
            successful = (previous.get("last_successful") if previous is not None else None)
            if result.status_ok:
                successful = {"timestamp": timestamp, "fingerprint": result.fingerprint}
            outcome = {"timestamp": timestamp, "fingerprint": result.fingerprint,
                       "status_ok": result.status_ok, "last_successful": successful}
            if record.get("check") != outcome:
                record["check"] = outcome
                inventory.save()
            return
        return


class CheckSession:
    """Load and save full checking results for one block-info file.

    [check_code_block.check_block()](check_code_block.py) runs the tools; this object
    handles saved results. An existing [Catalog](catalog.py) supplies authoritative
    results. Before checking, the session captures the current record's source name,
    generation, metadata digest, and fingerprint, then requires that identity to remain
    current when saving. Generations survive source deletion and recreation, so
    identical recreated metadata does not make an old session current again.

    Without a catalog, the session can use standalone block_checks.json beside the
    metadata. A catalog appearing during that check causes saving to fail, requiring a
    new check against its recorded source relationships.
    """

    def __init__(self, json_file: str,
                 expected_block: blocks.CodeBlock | None = None, *,
                 defer_inventory_for: Path | None = None) -> None:
        """Capture the current catalog identity for a block-info path.

        json_file is resolved from the caller's working directory. The
        constructor uses [catalog.locate()](catalog.py) to find the nearest
        catalog in its ancestors. If one exists, the record must be current and
        the actual metadata bytes must match its metadata_hash. Otherwise
        [ConflictError](catalog.py) is raised. Path, metadata-reading, and
        catalog errors propagate.

        expected_block optionally supplies the declarations copied or queued by
        the caller. With a catalog, the constructor reconstructs a CodeBlock
        from the same metadata bytes and compares its serialized fields with
        expected_block. A mismatch raises ConflictError before tool probes.
        None skips that additional comparison; without a catalog it is not
        performed. Metadata decoding, object construction, and serialization
        errors can propagate. The constructor creates no state, runs no tools,
        and loads no checking result.

        defer_inventory_for is the resolved build root whose inventory JSON the
        parent checking process refreshes after parallel checks. Its catalog also
        uses the parallel lock wait and retries transient catalog lock failures.
        """
        self.path = Path(json_file).resolve()
        self.catalog = catalog.locate(self.path, parallel_root=defer_inventory_for)
        self._parallel_catalog = self.catalog is not None and self.catalog.root == defer_inventory_for
        self.reference = (self.path.relative_to(self.catalog.root).as_posix()
                          if self.catalog is not None else "")
        self.token = (self._catalog_operation(self.catalog.token, self.reference)
                      if self.catalog is not None else None)
        self._loaded_raw: dict[str, Any] | None = None
        self._loaded_normalized: str | None = None
        if self.catalog is not None:
            if self.token is None:
                raise catalog.ConflictError("Block is not current in the catalog: " + str(self.path))
            metadata = self.path.read_bytes()
            if digest(metadata) != self.token["metadata_hash"]:
                raise catalog.ConflictError("Block metadata does not match catalog: " + str(self.path))
            if expected_block is not None:
                current = blocks.CodeBlock(**json.loads(metadata))
                if json.dumps(vars(current), sort_keys=True) != json.dumps(vars(expected_block), sort_keys=True):
                    raise catalog.ConflictError("Queued block declarations changed: " + str(self.path))

    def _catalog_operation(self, operation: Callable[..., _T], *args: Any, **kwargs: Any) -> _T:
        if self._parallel_catalog:
            return catalog.retry_busy(self.path, lambda: operation(*args, **kwargs))
        return operation(*args, **kwargs)

    def load(self) -> checks.BlockCheck | None:
        """Return a saved BlockCheck when its overall and recorded phase times are known.

        With a catalog, the method reads [Catalog.result()](catalog.py); it does not
        fall back to result JSON. Without one, it reads block_checks.json beside the
        metadata. No saved result, no regular standalone result file, or a timestamp
        rejected by [catalog.reusable_times()](catalog.py) makes the method return None
        for fresh checking. JSON, construction, reading, and catalog errors can
        propagate.

        A catalog load retains the exact raw payload and the serialized fields and types
        of the constructed [BlockCheck](checks.py), for later conditional reuse. If the
        raw payload omits completed_checks, the constructed BlockCheck has
        completed_checks=None; the method does not reconstruct the list of phase names.
        It does not decide whether inputs, logs, or requested phases remain compatible;
        [cache.can_reuse()](cache.py) does that.
        """
        if self.catalog is None:
            path = self.path.parent / constants.BLOCK_CHECKS_FILENAME
            if not path.is_file():
                return None
            try:
                value = catalog.validate_result(json.loads(path.read_text()))
            except catalog.CatalogError:
                return None
            if not catalog.reusable_times(value):
                return None
            return checks.BlockCheck(**value)
        value = self._catalog_operation(self.catalog.result, self.reference)
        if value is None or not catalog.reusable_times(value):
            return None
        result = checks.BlockCheck(**value)
        self._loaded_raw = copy.deepcopy(value)
        self._loaded_normalized = json.dumps(vars(result), sort_keys=True, default=lambda item: vars(item))
        return result

    def save(self, result: checks.BlockCheck, current_fingerprint: str | None,
             reused: bool = False) -> None:
        """Save an actual checking result, or conditionally retain a loaded result.

        Args:
            result (checks.BlockCheck): Fresh outcome or unchanged result returned by
                this session's [load()](inventory.py).
            current_fingerprint (str, optional): Current checking-input digest from
                [cache.input_fingerprint()](cache.py), or None when unavailable.
            reused (bool): True only for a compatible result loaded by this session.
                Defaults to False for a fresh result.

        With a catalog, a fresh result records sorted completed phase names. Reuse
        requires a successful load in this session and identical serialized fields and
        types; otherwise [CatalogError](catalog.py) is raised. The method submits the exact
        loaded raw payload on reuse, preserving omitted optional keys and original times.
        [Catalog.publish()](catalog.py) checks both the captured record identity and,
        for reuse, that the stored raw result has not changed or disappeared. A conflict
        raises [ConflictError](catalog.py) instead of overwriting newer results.

        Full result and descriptive summary commit together. An unchanged raw payload
        is not rewritten, though its summary may change. JSON exports follow the commit;
        an [ExportError](catalog.py) can therefore report failure after the result is saved.
        The method returns None; serialization, conflict, storage, and export errors
        propagate. It runs no tools and does not decide compatibility itself.

        Without a catalog, the method rejects a catalog created since construction.
        Otherwise, it writes a fresh block_checks.json beside the metadata, independently
        of the caller's cwd, and calls [record_check()](inventory.py) for a matching legacy
        summary. Reuse leaves that result file unchanged. Standalone result and summary
        writes are separate and are not rolled back together.
        """
        if self.catalog is not None:
            assert self.token is not None
            if not reused:
                result.completed_checks = sorted(result.checks)
            value = json.loads(json.dumps(vars(result), default=lambda item: vars(item)))
            if reused:
                if self._loaded_raw is None or json.dumps(value, sort_keys=True) != self._loaded_normalized:
                    raise catalog.CatalogError("Reused result must match evidence loaded by this session")
                value = copy.deepcopy(self._loaded_raw)
            self._catalog_operation(
                self.catalog.publish, self.reference, value, self.token, current_fingerprint,
                expected_result=value if reused else None,
                export_inventory=not self._parallel_catalog)
            return
        if catalog.locate(self.path) is not None:
            raise catalog.ConflictError("Catalog ownership initialized during checking; rerun: " + str(self.path))
        if not reused:
            result.to_json_file(str(self.path.parent / constants.BLOCK_CHECKS_FILENAME))
        record_check(str(self.path), result, current_fingerprint, reused=reused)
