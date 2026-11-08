from __future__ import annotations

import copy
import hashlib
import json
import math
import os
from pathlib import Path
import shutil
import tempfile
from typing import Any

from . import blocks
from . import checks
from . import constants
from . import fmt_utils
from . import identities
from .extraction_cache import STATE_DIRECTORY


def digest(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def fingerprint(value: Any) -> str:
    return digest(json.dumps(value, sort_keys=True).encode("utf-8"))


def _is_digest(value: Any) -> bool:
    return (isinstance(value, str) and len(value) == 64 and
            all(character in "0123456789abcdef" for character in value))


def _is_timestamp(value: Any) -> bool:
    if not isinstance(value, (int, float)) or isinstance(value, bool):
        return False
    try:
        return value >= 0 and math.isfinite(value)
    except OverflowError:
        return False


def record_fingerprint(block: dict[str, Any], files: dict[str, str]) -> str:
    declarations = {key: value for key, value in block.items()
                    if key not in {"rst_file", "line_start", "line_end", "active",
                                   "occurrence_id", "extraction", "text_hash",
                                   "text_hash_short"}}
    return fingerprint({"declarations": declarations, "files": files})


def project_fingerprints(records: dict[str, Any]) -> dict[str, str]:
    projects: dict[str, list[list[str]]] = {}
    for reference, record in records.items():
        block = record["block"]
        projects.setdefault(block["project"], []).append(
            [block.get("occurrence_id") or reference, record["fingerprint"]])
    return {project: fingerprint(sorted(values))
            for project, values in sorted(projects.items())}


def _validate_owned_record(source: str, reference: Any, record: Any) -> None:
    if (not isinstance(reference, str) or Path(reference).is_absolute() or
            Path(reference).as_posix() != reference or
            len(Path(reference).parts) < 4 or Path(reference).parts[0] != "projects" or
            ".." in Path(reference).parts or
            Path(reference).name != constants.BLOCK_INFO_FILENAME or
            not isinstance(record, dict) or not isinstance(record.get("block"), dict)):
        raise ValueError("Invalid inventoried record: " + str(reference))
    owner = record["block"]
    if (not isinstance(owner.get("rst_file"), str) or
            identities.source_path(owner["rst_file"]) != source or
            not isinstance(owner.get("project"), str) or not owner["project"] or
            type(owner.get("line_start")) is not int or
            type(owner.get("line_end")) is not int or
            owner["line_end"] <= owner["line_start"] or
            Path(reference).parent.parent !=
            Path("projects/" + owner["project"].replace(".", "/")) or
            (owner.get("occurrence_id") is not None and
             not _is_digest(owner["occurrence_id"]))):
        raise ValueError("Invalid inventoried block identity: " + reference)


def _ownership_records(records: dict[str, Any]) -> dict[str, Any]:
    return {reference: {"block": {name: record["block"].get(name)
                                 for name in ("rst_file", "project", "line_start",
                                              "line_end", "occurrence_id")}}
            for reference, record in records.items()}


def validate_sources(sources: Any) -> dict[str, Any]:
    if not isinstance(sources, dict):
        raise ValueError("Invalid source inventory mapping")
    for source, entry in sources.items():
        if (not isinstance(source, str) or not Path(source).is_absolute() or
                not isinstance(entry, dict) or "sha256" not in entry or
                type(entry.get("complete")) is not bool or
                (entry.get("sha256") is not None and not _is_digest(entry["sha256"])) or
                (entry["complete"] and not _is_digest(entry.get("sha256"))) or
                not isinstance(entry.get("records"), dict) or
                not isinstance(entry.get("retained_records", {}), dict) or
                (entry["complete"] and bool(entry.get("retained_records"))) or
                bool(set(entry["records"]) & set(entry.get("retained_records", {})))):
            raise ValueError("Invalid source inventory entry: " + str(source))
        for reference, record in entry.get("retained_records", {}).items():
            _validate_owned_record(source, reference, record)
        for reference, record in entry["records"].items():
            _validate_owned_record(source, reference, record)
            if (not _is_digest(record.get("metadata_sha256")) or
                    not _is_digest(record.get("text_sha256")) or
                    not isinstance(record.get("files"), dict)):
                raise ValueError("Invalid inventoried record: " + str(reference))
            block = blocks.CodeBlock(**record["block"])
            if (not isinstance(block.text, str) or
                    digest(block.text.encode("utf-8")) != record["text_sha256"] or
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
    def __init__(self, build_dir: str | Path) -> None:
        self.root = Path(build_dir).resolve()
        self.path = _inventory_path(self.root)
        self.sources: dict[str, Any] = {}
        if os.path.lexists(self.path):
            if not self.path.is_file():
                raise ValueError("Source inventory is not a regular file: " + str(self.path))
            try:
                data = json.loads(self.path.read_text())
                if (not isinstance(data, dict) or type(data.get("schema")) is not int or
                        data["schema"] != 1):
                    raise ValueError("Unsupported source inventory schema")
                self.sources = validate_sources(data.get("sources"))
            except (TypeError, ValueError, RecursionError) as error:
                raise ValueError("Invalid source inventory: " + str(self.path)) from error

    def save(self) -> None:
        validate_sources(self.sources)
        self.path = _inventory_path(self.root)
        self.path.parent.mkdir(parents=True, exist_ok=True)
        temporary: str | None = None
        try:
            with tempfile.NamedTemporaryFile(mode="w", dir=self.path.parent,
                                             prefix=".inventory-", delete=False) as output:
                temporary = output.name
                json.dump({"schema": 1, "sources": self.sources}, output,
                          sort_keys=True, indent=2)
            os.replace(temporary, self.path)
            temporary = None
        finally:
            if temporary is not None:
                try:
                    Path(temporary).unlink(missing_ok=True)
                except OSError as error:
                    fmt_utils.warning(temporary, "Inventory temporary file was not removed: " + str(error))

    def record(self, reference: str, source: str) -> dict[str, Any]:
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
        return {"block": payload, "metadata_sha256": digest(path.read_bytes()),
                "text_sha256": digest(block.text.encode("utf-8")), "files": files,
                "fingerprint": record_fingerprint(payload, files), "check": None}

    def _legacy_records(self, source: str) -> dict[str, Any]:
        records = {}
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
                       partial: bool = False) -> None:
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
        if partial and previous is not None and previous["sha256"] == source_digest:
            retained = {}
            for reference, record in previous["records"].items():
                try:
                    path = (self.root / reference).resolve()
                    if (path.is_relative_to(self.root) and path.is_file() and
                            digest(path.read_bytes()) == record["metadata_sha256"]):
                        retained[reference] = record
                except (OSError, ValueError, RuntimeError):
                    continue
            records = {**retained, **records}
        if not partial:
            for reference, record in old_records.items():
                if reference in records:
                    continue
                path = (self.root / reference).resolve()
                if not path.is_relative_to(self.root):
                    raise ValueError("Obsolete inventory record escapes the build directory")
                if path.relative_to(self.root).as_posix() in records:
                    continue
                current = blocks.CodeBlock.from_json_file(str(path))
                if current is None and path.parent.exists():
                    raise ValueError("Obsolete owned record is unavailable: " + str(path))
                old = record["block"]
                if (current is not None and isinstance(current.rst_file, str) and
                        identities.source_path(str(self.root / current.rst_file)) == source and
                        current.project == old["project"] and
                        current.occurrence_id == old.get("occurrence_id") and
                        (current.occurrence_id is not None or
                         (current.line_start == old["line_start"] and
                          current.line_end == old["line_end"]))):
                    shutil.rmtree(path.parent)
        entry = {"sha256": source_digest, "complete": complete,
                 "records": records, "projects": project_fingerprints(records)}
        if partial:
            retained_records = _ownership_records(
                {reference: record for reference, record in old_records.items()
                 if reference not in records})
            if retained_records:
                entry["retained_records"] = retained_records
        self.sources[source] = entry
        self.save()

    def invalidate_source(self, source: str) -> None:
        source = identities.source_path(source)
        previous = self.sources.get(source)
        owned = ({**previous.get("retained_records", {}), **previous["records"]}
                 if previous is not None else self._legacy_records(source))
        entry = {"sha256": None, "complete": False, "records": {}, "projects": {}}
        if owned:
            entry["retained_records"] = _ownership_records(owned)
        self.sources[source] = entry
        self.save()

    def selected_sources(self, selection: dict[str, list[str]]) -> dict[str, Any]:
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
                "sha256": current["sha256"] if current is not None else None,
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
    path = Path(json_file).resolve()
    for root in path.parents:
        if not os.path.lexists(root / STATE_DIRECTORY):
            continue
        inventory = Inventory(root)
        if not os.path.lexists(inventory.path):
            continue
        reference = path.relative_to(root).as_posix()
        for entry in inventory.sources.values():
            record = entry["records"].get(reference)
            if record is None:
                continue
            if digest(path.read_bytes()) != record["metadata_sha256"]:
                raise ValueError("Checked metadata does not match source inventory: " + str(path))
            if result.fingerprint != current_fingerprint or type(result.status_ok) is not bool:
                raise ValueError("Check result does not match current checking identity")
            previous = record.get("check")
            if reused:
                saved = json.loads((path.parent / constants.BLOCK_CHECKS_FILENAME).read_text())
                timestamp = saved.get("timestamp") if isinstance(saved, dict) else None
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
                successful = {"timestamp": result.timestamp, "fingerprint": result.fingerprint}
            outcome = {"timestamp": result.timestamp, "fingerprint": result.fingerprint,
                       "status_ok": result.status_ok, "last_successful": successful}
            if record.get("check") != outcome:
                record["check"] = outcome
                inventory.save()
            return
        return
