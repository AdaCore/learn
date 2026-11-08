from __future__ import annotations

from collections.abc import Callable, Iterator
from contextlib import contextmanager
import copy
import fcntl
import hashlib
import json
import math
import os
from pathlib import Path
import sqlite3
import tempfile
import time
from typing import Any

from . import fmt_utils


SCHEMA = 1
BUSY_TIMEOUT = 1.0
STATE_DIRECTORY = ".rst_pipeline"


class CatalogError(ValueError):
    pass


class ConflictError(CatalogError):
    pass


class ExportError(CatalogError):
    pass


def _json(value: Any) -> str:
    return json.dumps(value, sort_keys=True, ensure_ascii=True)


def _key(value: str) -> bytes:
    return os.fsencode(value)


def _name(value: bytes) -> str:
    return os.fsdecode(value)


def _projection(value: str | None) -> bytes | None:
    return value.encode("utf-8", errors="surrogatepass") if value is not None else None


def _structure(entry: dict[str, Any] | None) -> Any:
    value = copy.deepcopy(entry)
    if value is not None:
        for record in value["records"].values():
            record.pop("check", None)
    return value


def _time(value: Any) -> bool:
    try:
        return type(value) in (int, float) and value >= 0 and math.isfinite(value)
    except OverflowError:
        return False


def validate_result(value: Any) -> dict[str, Any]:
    if (not isinstance(value, dict) or
            not isinstance(value.get("text_hash"), str) or
            not isinstance(value.get("text_hash_short"), str) or
            value.get("status_ok") is not None and type(value["status_ok"]) is not bool or
            value.get("timestamp") is not None and not _time(value["timestamp"]) or
            value.get("fingerprint") is not None and not isinstance(value["fingerprint"], str) or
            not isinstance(value.get("checks", {}), dict) or
            value.get("completed_checks") is not None and
            (not isinstance(value["completed_checks"], list) or
             any(not isinstance(name, str) for name in value["completed_checks"]))):
        raise CatalogError("Invalid catalog checking evidence")
    for name, phase in value.get("checks", {}).items():
        if (not isinstance(name, str) or not isinstance(phase, dict) or
                phase.get("timestamp") is not None and not _time(phase["timestamp"]) or
                phase.get("status_ok") is not None and type(phase["status_ok"]) is not bool or
                phase.get("returncode") is not None and type(phase["returncode"]) is not int or
                any(phase.get(field) is not None and not isinstance(phase[field], str)
                    for field in ("version", "cmdline", "logfile")) or
                set(phase) - {"timestamp", "status_ok", "returncode", "version", "cmdline", "logfile"}):
            raise CatalogError("Invalid catalog phase evidence: " + str(name))
    if set(value) - {"text_hash", "text_hash_short", "timestamp", "status_ok", "fingerprint",
                     "checks", "completed_checks"}:
        raise CatalogError("Unknown catalog checking evidence fields")
    return value


def reusable_times(value: dict[str, Any]) -> bool:
    return _time(value.get("timestamp")) and all(
        _time(phase.get("timestamp")) for phase in value.get("checks", {}).values())


def _state_path(root: Path, name: str) -> Path:
    path = root / STATE_DIRECTORY / name
    try:
        parent = path.parent
        if os.path.lexists(parent):
            parent.stat()
            if not parent.is_dir():
                raise CatalogError("Catalog state location is not a directory")
        if not path.resolve().is_relative_to(root):
            raise CatalogError("Catalog path escapes the build directory")
        if os.path.lexists(path):
            path.stat()
            if not path.is_file():
                raise CatalogError("Catalog state is not a regular file: " + str(path))
    except (OSError, RuntimeError) as error:
        raise CatalogError("Catalog path is unavailable: " + str(path)) from error
    return path


def _atomic_json(path: Path, value: Any) -> None:
    temporary: str | None = None
    try:
        with tempfile.NamedTemporaryFile(mode="w", dir=path.parent,
                                         prefix=".catalog-export-", delete=False) as output:
            temporary = output.name
            json.dump(value, output, indent=2, sort_keys=True)
        os.replace(temporary, path)
        temporary = None
    finally:
        if temporary is not None:
            try:
                Path(temporary).unlink(missing_ok=True)
            except OSError as error:
                fmt_utils.warning(temporary, "Catalog export temporary was not removed: " + str(error))


class Catalog:
    def __init__(self, build_dir: str | Path) -> None:
        self.root = Path(build_dir).resolve()
        try:
            self.root.stat()
        except FileNotFoundError:
            pass
        except OSError as error:
            raise CatalogError("Catalog build directory is unavailable: " + str(self.root)) from error
        else:
            if not self.root.is_dir():
                raise CatalogError("Catalog build root is not a directory: " + str(self.root))
        self.path = _state_path(self.root, "catalog.sqlite3")
        if self.exists:
            with self._connection() as connection:
                self._validate(connection)

    @property
    def exists(self) -> bool:
        return os.path.lexists(self.path)

    @contextmanager
    def _connection(self, writable: bool = False) -> Iterator[sqlite3.Connection]:
        connection: sqlite3.Connection | None = None
        try:
            path = _state_path(self.root, "catalog.sqlite3")
            connection = sqlite3.connect(path.as_uri() + ("?mode=rw" if writable else "?mode=ro"),
                                         uri=True, timeout=BUSY_TIMEOUT, isolation_level=None)
            connection.row_factory = sqlite3.Row
            connection.execute("PRAGMA foreign_keys=ON")
            connection.execute("PRAGMA busy_timeout=" + str(int(BUSY_TIMEOUT * 1000)))
            if writable:
                connection.execute("PRAGMA synchronous=FULL")
            self._validate(connection)
            yield connection
        except (sqlite3.Error, OSError, TypeError, ValueError, KeyError, IndexError, OverflowError, RecursionError) as error:
            if isinstance(error, CatalogError):
                raise
            raise CatalogError("Catalog operation failed: " + str(self.path) + ": " + str(error)) from error
        finally:
            if connection is not None:
                connection.close()

    def _validate(self, connection: sqlite3.Connection) -> None:
        if connection.execute("PRAGMA user_version").fetchone()[0] != SCHEMA:
            raise CatalogError("Unsupported catalog schema: " + str(self.path))
        for statement in (
                "SELECT source,payload,generation FROM sources LIMIT 0",
                "SELECT source,generation FROM source_generations LIMIT 0",
                "SELECT reference,source,project,payload,fingerprint,metadata_sha256 FROM records LIMIT 0",
                "SELECT source,reference,payload FROM retained LIMIT 0",
                "SELECT reference,generation,metadata_sha256,payload,fingerprint,status_ok,timestamp FROM results LIMIT 0",
                "SELECT reference,name,version,status_ok,timestamp,returncode,cmdline,logfile FROM phases LIMIT 0",
                "SELECT reference,message FROM discovery_errors LIMIT 0"):
            connection.execute(statement)

    @contextmanager
    def _writer(self) -> Iterator[None]:
        lock = _state_path(self.root, "catalog.lock")
        lock.parent.mkdir(parents=True, exist_ok=True)
        descriptor = os.open(lock, os.O_CREAT | os.O_RDWR, 0o600)
        try:
            deadline = time.monotonic() + BUSY_TIMEOUT
            while True:
                try:
                    fcntl.flock(descriptor, fcntl.LOCK_EX | fcntl.LOCK_NB)
                    break
                except BlockingIOError as error:
                    if time.monotonic() >= deadline:
                        raise CatalogError("Catalog writer lock timed out: " + str(lock)) from error
                    time.sleep(0.01)
            yield
        except OSError as error:
            raise CatalogError("Catalog writer failed: " + str(error)) from error
        finally:
            os.close(descriptor)

    def _reference(self, reference: str) -> str:
        path = (self.root / reference).resolve()
        if not path.is_relative_to(self.root):
            raise CatalogError("Catalog record escapes the build directory: " + reference)
        return path.relative_to(self.root).as_posix()

    def source_names(self) -> list[str]:
        if not self.exists:
            return []
        with self._connection() as connection:
            return [_name(row[0]) for row in connection.execute("SELECT source FROM sources ORDER BY source")]

    def sources(self, names: list[str] | None = None) -> tuple[dict[str, Any], dict[str, int]]:
        values: dict[str, Any] = {}
        generations: dict[str, int] = {}
        if not self.exists or names == []:
            return values, generations
        with self._connection() as connection:
            queries = [("SELECT source,payload,generation FROM sources ORDER BY source", ())] if names is None else [
                ("SELECT source,payload,generation FROM sources WHERE source=?", (_key(name),))
                for name in sorted(set(names))]
            for query, parameters in queries:
                for row in connection.execute(query, parameters):
                    name = _name(row["source"])
                    values[name] = json.loads(row["payload"])
                    generations[name] = row["generation"]
        return values, generations

    def records(self, references: list[str] | None = None,
                projects: list[str] | None = None) -> dict[str, dict[str, Any]]:
        if not self.exists or references == [] or projects == []:
            return {}
        values: dict[str, dict[str, Any]] = {}
        with self._connection() as connection:
            queries: list[tuple[str, tuple[Any, ...]]]
            if references is not None:
                queries = [("SELECT reference,source,payload FROM records WHERE reference=?",
                            (_key(self._reference(reference)),)) for reference in references]
            elif projects is not None:
                queries = []
                for project in projects:
                    prefix = _key("projects/" + project.replace(".", "/") + "/")
                    queries.append(("SELECT reference,source,payload FROM records WHERE reference>=? AND reference<?",
                                    (prefix, prefix[:-1] + b"0")))
            else:
                queries = [("SELECT reference,source,payload FROM records ORDER BY reference", ())]
            for query, parameters in queries:
                for row in connection.execute(query, parameters):
                    reference = _name(row["reference"])
                    source = _name(row["source"])
                    record = json.loads(row["payload"])
                    from .inventory import validate_sources, project_fingerprints
                    records = {reference: record}
                    validate_sources({source: {"sha256": None, "complete": False,
                                               "records": records,
                                               "projects": project_fingerprints(records)}})
                    values[reference] = {"source": source, "record": record}
        return values

    def token(self, reference: str) -> dict[str, Any] | None:
        if not self.exists:
            return None
        with self._connection() as connection:
            row = connection.execute(
                "SELECT r.source,s.generation,r.metadata_sha256,r.fingerprint FROM records r "
                "JOIN sources s ON s.source=r.source WHERE r.reference=?",
                (_key(self._reference(reference)),)).fetchone()
            return ({"source": _name(row["source"]), "generation": row["generation"],
                     "metadata_sha256": row["metadata_sha256"], "fingerprint": row["fingerprint"]}
                    if row is not None else None)

    def result(self, reference: str) -> dict[str, Any] | None:
        if not self.exists:
            return None
        with self._connection() as connection:
            row = connection.execute(
                "SELECT e.payload,e.generation,e.metadata_sha256,s.generation AS current_generation,"
                "r.metadata_sha256 AS current_metadata FROM results e "
                "JOIN records r ON r.reference=e.reference JOIN sources s ON s.source=r.source "
                "WHERE e.reference=?", (_key(self._reference(reference)),)).fetchone()
            if row is None:
                return None
            if (row["generation"] != row["current_generation"] or
                    row["metadata_sha256"] != row["current_metadata"]):
                raise CatalogError("Catalog evidence belongs to a retired record")
            return validate_result(json.loads(row["payload"]))

    def query_results(self, status_ok: bool | None = None, phase: str | None = None,
                      version: str | None = None, before: float | None = None) -> list[dict[str, Any]]:
        if not self.exists:
            return []
        query = "SELECT DISTINCT e.reference,e.payload FROM results e"
        clauses: list[str] = []
        parameters: list[Any] = []
        if phase is not None or version is not None:
            query += " JOIN phases p ON p.reference=e.reference"
            for column, value in (("p.name", phase), ("p.version", version)):
                if value is not None:
                    clauses.append(column + "=?")
                    parameters.append(_projection(value))
        if status_ok is not None:
            clauses.append("e.status_ok=?")
            parameters.append(int(status_ok))
        if before is not None:
            clauses.append("e.reference IN (SELECT reference FROM results WHERE timestamp IS NULL "
                           "UNION ALL SELECT reference FROM results WHERE timestamp<?)")
            parameters.append(before)
        if clauses:
            query += " WHERE " + " AND ".join(clauses)
        query += " ORDER BY e.reference"
        with self._connection() as connection:
            return [{"reference": _name(row["reference"]),
                     "result": validate_result(json.loads(row["payload"]))}
                    for row in connection.execute(query, parameters)]

    def unverified(self, phase: str, version: str) -> list[str]:
        if not self.exists:
            return []
        with self._connection() as connection:
            return [_name(row[0]) for row in connection.execute(
                "SELECT r.reference FROM records r WHERE NOT EXISTS "
                "(SELECT 1 FROM phases p WHERE p.reference=r.reference AND p.name=? AND p.version=?) "
                "ORDER BY r.reference", (_projection(phase), _projection(version)))]

    def errors(self, references: list[str] | None = None,
               projects: list[str] | None = None) -> dict[str, str]:
        if not self.exists or references == [] or projects == []:
            return {}
        values: dict[str, str] = {}
        queries: list[tuple[str, tuple[Any, ...]]]
        if references is not None:
            queries = [("SELECT reference,message FROM discovery_errors WHERE reference=?",
                        (_key(self._reference(reference)),)) for reference in references]
        elif projects is not None:
            queries = []
            for project in projects:
                prefix = _key("projects/" + project.replace(".", "/") + "/")
                queries.append(("SELECT reference,message FROM discovery_errors WHERE reference>=? AND reference<?",
                                (prefix, prefix[:-1] + b"0")))
        else:
            queries = [("SELECT reference,message FROM discovery_errors ORDER BY reference", ())]
        with self._connection() as connection:
            for query, parameters in queries:
                for row in connection.execute(query, parameters):
                    message = row[1]
                    if not isinstance(message, bytes):
                        raise CatalogError("Invalid catalog discovery message projection")
                    values[_name(row[0])] = message.decode("utf-8", errors="surrogatepass")
        return values

    def _schema(self, connection: sqlite3.Connection) -> None:
        for statement in (
                "CREATE TABLE source_generations(source BLOB PRIMARY KEY,generation INTEGER NOT NULL CHECK(generation>0 AND typeof(generation)='integer'))",
                "CREATE TABLE sources(source BLOB PRIMARY KEY,payload TEXT NOT NULL,generation INTEGER NOT NULL CHECK(generation>0 AND typeof(generation)='integer'))",
                "CREATE TABLE records(reference BLOB PRIMARY KEY,source BLOB NOT NULL REFERENCES sources(source) ON DELETE CASCADE,project BLOB NOT NULL,payload TEXT NOT NULL,fingerprint TEXT NOT NULL,metadata_sha256 TEXT NOT NULL)",
                "CREATE INDEX records_source ON records(source)",
                "CREATE INDEX records_project ON records(project)",
                "CREATE TABLE retained(source BLOB NOT NULL REFERENCES sources(source) ON DELETE CASCADE,reference BLOB NOT NULL,payload TEXT NOT NULL,PRIMARY KEY(source,reference))",
                "CREATE TABLE results(reference BLOB PRIMARY KEY REFERENCES records(reference) ON DELETE CASCADE,generation INTEGER NOT NULL,metadata_sha256 TEXT NOT NULL,payload TEXT NOT NULL,fingerprint BLOB,status_ok INTEGER,timestamp REAL)",
                "CREATE INDEX results_status ON results(status_ok)",
                "CREATE INDEX results_timestamp ON results(timestamp)",
                "CREATE TABLE phases(reference BLOB NOT NULL REFERENCES results(reference) ON DELETE CASCADE,name BLOB NOT NULL,version BLOB,status_ok INTEGER,timestamp REAL,returncode INTEGER,cmdline BLOB,logfile BLOB,PRIMARY KEY(reference,name))",
                "CREATE INDEX phases_version ON phases(name,version)",
                "CREATE INDEX phases_any_version ON phases(version)",
                "CREATE TABLE discovery_errors(reference BLOB PRIMARY KEY,message BLOB NOT NULL)",
                "PRAGMA user_version=1"):
            connection.execute(statement)

    def _source(self, connection: sqlite3.Connection, source: str,
                entry: dict[str, Any], generation: int) -> None:
        source_key = _key(source)
        connection.execute("INSERT INTO source_generations VALUES(?,?) ON CONFLICT(source) DO UPDATE SET "
                           "generation=MAX(source_generations.generation,excluded.generation)",
                           (source_key, generation))
        connection.execute("INSERT INTO sources VALUES(?,?,?) ON CONFLICT(source) DO UPDATE SET "
                           "payload=excluded.payload,generation=excluded.generation",
                           (source_key, _json(entry), generation))
        old = {row[0]: row[1] for row in connection.execute(
            "SELECT reference,fingerprint FROM records WHERE source=?", (source_key,))}
        current: dict[bytes, dict[str, Any]] = {}
        for reference, record in entry["records"].items():
            key = _key(self._reference(reference))
            if key in current and current[key] != record:
                raise CatalogError("Conflicting catalog aliases: " + reference)
            current[key] = record
        for key in old.keys() - current.keys():
            connection.execute("DELETE FROM records WHERE reference=?", (key,))
        for key, record in current.items():
            owner = connection.execute("SELECT source FROM records WHERE reference=?", (key,)).fetchone()
            if owner is not None and owner[0] != source_key:
                raise CatalogError("Catalog record belongs to another source: " + _name(key))
            connection.execute("INSERT INTO records VALUES(?,?,?,?,?,?) ON CONFLICT(reference) DO UPDATE SET "
                               "payload=excluded.payload,project=excluded.project,fingerprint=excluded.fingerprint,"
                               "metadata_sha256=excluded.metadata_sha256",
                               (key, source_key, _key(record["block"]["project"]), _json(record),
                                record["fingerprint"], record["metadata_sha256"]))
            if old.get(key) == record["fingerprint"]:
                connection.execute("UPDATE results SET generation=?,metadata_sha256=? WHERE reference=?",
                                   (generation, record["metadata_sha256"], key))
            else:
                connection.execute("DELETE FROM results WHERE reference=?", (key,))
            connection.execute("DELETE FROM discovery_errors WHERE reference=?", (key,))
        connection.execute("DELETE FROM retained WHERE source=?", (source_key,))
        for reference, record in entry.get("retained_records", {}).items():
            connection.execute("INSERT INTO retained VALUES(?,?,?)", (source_key, _key(reference), _json(record)))

    def _result(self, connection: sqlite3.Connection, reference: str,
                value: dict[str, Any], generation: int, metadata: str) -> bool:
        validate_result(value)
        key = _key(self._reference(reference))
        payload = _json(value)
        value = json.loads(payload)
        old = connection.execute("SELECT payload FROM results WHERE reference=?", (key,)).fetchone()
        if old is not None and old[0] == payload:
            return False
        connection.execute("INSERT INTO results VALUES(?,?,?,?,?,?,?) ON CONFLICT(reference) DO UPDATE SET "
                           "generation=excluded.generation,metadata_sha256=excluded.metadata_sha256,payload=excluded.payload,"
                           "fingerprint=excluded.fingerprint,status_ok=excluded.status_ok,timestamp=excluded.timestamp",
                           (key, generation, metadata, payload, _projection(value.get("fingerprint")),
                            value.get("status_ok"), value.get("timestamp")))
        connection.execute("DELETE FROM phases WHERE reference=?", (key,))
        for name, phase in value.get("checks", {}).items():
            connection.execute("INSERT INTO phases VALUES(?,?,?,?,?,?,?,?)",
                               (key, _projection(name), _projection(phase.get("version")),
                                phase.get("status_ok"), phase.get("timestamp"), phase.get("returncode"),
                                _projection(phase.get("cmdline")), _projection(phase.get("logfile"))))
        return True

    def _initialize(self, sources: dict[str, Any], results: dict[str, Any],
                    errors: dict[str, str]) -> None:
        if self.exists:
            return
        descriptor, temporary = tempfile.mkstemp(prefix=".catalog-", suffix=".sqlite3", dir=self.path.parent)
        os.close(descriptor)
        connection: sqlite3.Connection | None = None
        try:
            connection = sqlite3.connect(temporary, timeout=BUSY_TIMEOUT, isolation_level=None)
            connection.execute("PRAGMA foreign_keys=ON")
            connection.execute("PRAGMA journal_mode=DELETE")
            connection.execute("PRAGMA synchronous=FULL")
            connection.execute("BEGIN IMMEDIATE")
            self._schema(connection)
            for source, entry in sources.items():
                self._source(connection, source, entry, 1)
            for reference, value in results.items():
                row = connection.execute("SELECT metadata_sha256 FROM records WHERE reference=?",
                                         (_key(self._reference(reference)),)).fetchone()
                if row is not None:
                    self._result(connection, reference, value, 1, row[0])
            for reference, message in errors.items():
                connection.execute("INSERT OR IGNORE INTO discovery_errors VALUES(?,?)", (_key(reference), _projection(message)))
            connection.execute("COMMIT")
            connection.close()
            connection = None
            os.replace(temporary, self.path)
        except (sqlite3.Error, OSError, TypeError, ValueError, KeyError, IndexError, OverflowError, RecursionError) as error:
            if isinstance(error, CatalogError):
                raise
            raise CatalogError("Catalog initialization failed: " + str(error)) from error
        finally:
            if connection is not None:
                connection.close()
            for name in (temporary, temporary + "-journal", temporary + "-wal", temporary + "-shm"):
                try:
                    Path(name).unlink(missing_ok=True)
                except OSError as error:
                    fmt_utils.warning(name, "Catalog temporary was not removed: " + str(error))

    def initialize(self, sources: dict[str, Any], results: dict[str, Any] | None = None,
                   errors: dict[str, str] | None = None) -> None:
        from .inventory import validate_sources
        validate_sources(sources)
        with self._writer():
            missing = not self.exists
            self._initialize(sources, results or {}, errors or {})
            if missing:
                try:
                    self._export_inventory()
                except (OSError, ValueError, TypeError) as error:
                    raise ExportError("Catalog initialized; inventory export failed; regenerate exports: " + str(error)) from error

    def _export_inventory(self) -> None:
        sources, _ = self.sources()
        _atomic_json(_state_path(self.root, "inventory.json"), {"schema": 1, "sources": sources})

    def apply(self, changes: dict[str, dict[str, Any] | None], baseline: dict[str, Any],
              generations: dict[str, int], initial_sources: dict[str, Any],
              initial_results: dict[str, Any], initial_errors: dict[str, str],
              before_commit: Callable[[], None] | None = None) -> None:
        from .inventory import validate_sources
        validate_sources({source: entry for source, entry in changes.items() if entry is not None})
        validate_sources(baseline)
        validate_sources(initial_sources)
        with self._writer():
            self._initialize(initial_sources, initial_results, initial_errors)
            with self._connection(writable=True) as connection:
                self._validate(connection)
                connection.execute("BEGIN IMMEDIATE")
                for source, requested in changes.items():
                    row = connection.execute("SELECT payload,generation FROM sources WHERE source=?", (_key(source),)).fetchone()
                    current = json.loads(row[0]) if row is not None else None
                    expected = baseline.get(source)
                    generation = row[1] if row is not None else None
                    expected_generation = generations.get(source)
                    if ((expected_generation is not None and generation != expected_generation) or
                            (expected_generation is None and _structure(current) != _structure(expected))):
                        raise ConflictError("Source changed concurrently; reload inventory: " + source)
                    if requested is None:
                        connection.execute("DELETE FROM sources WHERE source=?", (_key(source),))
                        continue
                    entry = copy.deepcopy(requested)
                    if current is not None:
                        for reference, record in entry["records"].items():
                            old = expected["records"].get(reference) if expected is not None else None
                            saved = current["records"].get(reference)
                            if (old is not None and saved is not None and
                                    record.get("check") != old.get("check") and
                                    saved.get("check") != old.get("check")):
                                raise ConflictError("Check summary changed concurrently; reload inventory: " + reference)
                            if (old is not None and saved is not None and
                                    record.get("check") == old.get("check") and
                                    record["fingerprint"] == saved["fingerprint"] and
                                    record["metadata_sha256"] == saved["metadata_sha256"]):
                                record["check"] = copy.deepcopy(saved.get("check"))
                    if generation is None:
                        history = connection.execute("SELECT generation FROM source_generations WHERE source=?",
                                                     (_key(source),)).fetchone()
                        generation = history[0] + 1 if history is not None else 1
                    elif _structure(entry) != _structure(current):
                        generation += 1
                    self._source(connection, source, entry, generation)
                if before_commit is not None:
                    before_commit()
                connection.execute("COMMIT")
            try:
                self._export_inventory()
            except (OSError, ValueError, TypeError) as error:
                raise ExportError("Catalog committed; inventory export failed; regenerate exports: " + str(error)) from error

    def publish(self, reference: str, result: dict[str, Any], token: dict[str, Any],
                current_fingerprint: str | None,
                expected_result: dict[str, Any] | None = None) -> None:
        from .inventory import _is_digest
        validate_result(result)
        if (type(result.get("status_ok")) is not bool or not _time(result.get("timestamp")) or
                current_fingerprint is not None and not _is_digest(current_fingerprint) or
                result.get("fingerprint") != current_fingerprint):
            raise CatalogError("Check result does not match current checking identity")
        if expected_result is not None:
            validate_result(expected_result)
            if _json(result) != _json(expected_result):
                raise CatalogError("Reused checking result differs from expected evidence")
        reference = self._reference(reference)
        with self._writer():
            with self._connection(writable=True) as connection:
                connection.execute("BEGIN IMMEDIATE")
                row = connection.execute(
                    "SELECT r.source,r.fingerprint,r.metadata_sha256,s.payload,s.generation FROM records r "
                    "JOIN sources s ON s.source=r.source WHERE r.reference=?", (_key(reference),)).fetchone()
                actual = ({"source": _name(row["source"]), "generation": row["generation"],
                           "metadata_sha256": row["metadata_sha256"], "fingerprint": row["fingerprint"]}
                          if row is not None else None)
                if actual != token or row is None:
                    raise ConflictError("Checked occurrence was replaced or removed: " + reference)
                metadata = hashlib.sha256((self.root / reference).read_bytes()).hexdigest()
                if metadata != row["metadata_sha256"]:
                    raise ConflictError("Checked metadata changed: " + reference)
                if expected_result is not None:
                    saved = connection.execute("SELECT payload FROM results WHERE reference=?",
                                               (_key(reference),)).fetchone()
                    if saved is None or saved["payload"] != _json(expected_result):
                        raise ConflictError("Reused checking evidence changed concurrently: " + reference)
                entry = json.loads(row["payload"])
                summary_changed = False
                for name, record in entry["records"].items():
                    if self._reference(name) != reference:
                        continue
                    previous = record.get("check")
                    successful = previous.get("last_successful") if previous is not None else None
                    if result["status_ok"]:
                        successful = {"timestamp": result["timestamp"], "fingerprint": current_fingerprint}
                    summary = {"timestamp": result["timestamp"], "fingerprint": current_fingerprint,
                               "status_ok": result["status_ok"], "last_successful": successful}
                    if previous != summary:
                        summary_changed = True
                        record["check"] = summary
                changed = self._result(connection, reference, result, row["generation"], metadata)
                if summary_changed:
                    connection.execute("UPDATE sources SET payload=? WHERE source=?", (_json(entry), row["source"]))
                    selected = next(record for name, record in entry["records"].items()
                                    if self._reference(name) == reference)
                    connection.execute("UPDATE records SET payload=? WHERE reference=?", (_json(selected), _key(reference)))
                connection.execute("COMMIT")
            try:
                if summary_changed:
                    self._export_inventory()
                if changed:
                    _atomic_json((self.root / reference).parent / "block_checks.json", result)
            except (OSError, ValueError, TypeError) as error:
                raise ExportError("Catalog committed; checking export failed; regenerate exports: " + str(error)) from error

    def regenerate_exports(self) -> None:
        if not self.exists:
            raise CatalogError("Cannot regenerate exports without an existing catalog: " + str(self.path))
        with self._writer():
            self._export_inventory()
            with self._connection() as connection:
                values = [(_name(row[0]), validate_result(json.loads(row[1])))
                          for row in connection.execute("SELECT reference,payload FROM results ORDER BY reference")]
            for reference, value in values:
                _atomic_json((self.root / reference).parent / "block_checks.json", value)


def locate(metadata: str | Path) -> Catalog | None:
    path = Path(metadata).resolve()
    for root in path.parents:
        if not os.path.lexists(root / STATE_DIRECTORY):
            continue
        store = Catalog(root)
        if store.exists:
            return store
    return None


if __name__ == "__main__":  # pragma: no cover
    import argparse
    parser = argparse.ArgumentParser(prog="python -m rst_code_example_pipeline.catalog")
    parser.add_argument("--build-dir", "-B", required=True)
    parser.add_argument("--export", action="store_true", required=True)
    arguments = parser.parse_args()
    try:
        Catalog(arguments.build_dir).regenerate_exports()
    except (CatalogError, OSError) as error:
        parser.exit(1, str(error) + "\n")
