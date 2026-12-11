"""Store which source documents produced current records and their full results.

[Catalog](catalog.py) uses [SQLite](https://www.sqlite.org/about.html), an
embedded database, in .rst_pipeline/catalog.sqlite3 below a build root.
It stores source entries, current block records, earlier paths retained for
cleanup, and raw overall/per-phase checking results. The pipeline also
exports JSON for existing consumers; once the database exists, those files
do not override it. Missing state is left untouched by construction/queries.

Each current record includes `metadata_hash`, the hash of the exact saved
block-information bytes, captured by
[Inventory.record()](inventory.py). Comparing those bytes before publishing a
result detects metadata edits even when the complete example's code is unchanged.

Writers compare source generations or checked-record tokens before committing
updates. Catalog transactions cover database state, not compiler execution,
source files, logs, or directories already removed by cleanup callbacks.
Exports are separate writes after commit. See the optional source-checkout
[catalog explanation](../../ARCHITECTURE.md#tracking-sources-across-extractions)
and [storage recovery](../../ARCHITECTURE.md#recovering-catalog-storage-and-exports).
"""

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
from typing import Any, TypeVar

from . import fmt_utils


SCHEMA = 1
BUSY_TIMEOUT = 1.0
PARALLEL_CHECK_TIMEOUT = 5.0
LOCK_RETRIES = 5
LOCK_RETRY_INITIAL_DELAY = 5
STATE_DIRECTORY = ".rst_pipeline"

_T = TypeVar("_T")


class CatalogError(ValueError):
    """Report invalid or unavailable catalog state or a rejected catalog operation.

    This ValueError subtype covers reported storage, schema, path, and result
    validation failures. An existing database failure does not authorize
    importing older JSON exports as a fallback. [ConflictError](catalog.py) and
    [ExportError](catalog.py) identify distinct update/recovery cases.
    """
    pass


class ConflictError(CatalogError):
    """Report that a source snapshot or checked-record token is no longer current.

    [Catalog.apply()](catalog.py) raises this for conflicting source generations
    or summaries. [Catalog.publish()](catalog.py) also rejects replaced owners,
    changed metadata, or changed expected result evidence. The requested
    transaction does not commit; callers must reload and repeat the relevant
    work rather than attach stale results to the current occurrence.
    """
    pass


class CatalogBusyError(CatalogError):
    """Report a writer lock timeout or a SQLite SQLITE_BUSY error."""


class ExportError(CatalogError):
    """Report that a database update committed but a later JSON export failed.

    Initialization, source saves, and result publication can raise this after
    committing. The database changes remain in place. Reload current state and
    use [Catalog.regenerate_exports()](catalog.py) to rewrite exports from an
    existing valid database; do not retry by importing stale JSON.
    """
    pass


def retry_busy(location: str | Path, operation: Callable[[], _T]) -> _T:
    """Retry a parallel checking catalog operation after a transient lock error.

    The operation must release its locks and close any unfinished transaction
    before raising CatalogBusyError. Report each retry and wait before
    starting the next attempt.
    """
    for retry in range(1, LOCK_RETRIES + 1):
        try:
            return operation()
        except CatalogBusyError as error:
            delay = LOCK_RETRY_INITIAL_DELAY * 2 ** (retry - 1)
            fmt_utils.warning(str(location),
                              f"{error}. Retry {retry} of {LOCK_RETRIES} "
                              f"in {delay} seconds.")
            time.sleep(delay)
    return operation()


def _json(value: Any) -> str:
    """Return value serialized as JSON with sorted keys and escaped Unicode.

    The function writes no file. Standard [JSON serialization](https://docs.python.org/3/library/json.html)
    errors propagate. Catalog payload comparisons use this representation,
    including its distinctions between serialized field types.
    """
    return json.dumps(value, sort_keys=True, ensure_ascii=True)


def _key(value: str) -> bytes:
    """Encode a source, project, or reference string as a filesystem key.

    Returns bytes from [os.fsencode()](https://docs.python.org/3/library/os.html#os.fsencode),
    without treating any characters as search patterns. Encoding errors
    propagate; this function does not normalize paths.
    """
    return os.fsencode(value)


def _name(value: bytes) -> str:
    """Decode stored filesystem-key bytes with
    [os.fsdecode()](https://docs.python.org/3/library/os.html#os.fsdecode).

    This reverses [_key()](catalog.py) for accepted filesystem strings. It does not
    interpret wildcard characters or normalize the returned name.
    """
    return os.fsdecode(value)


def _projection(value: str | None) -> bytes | None:
    """Encode an optional result or diagnostic string for database query fields.

    A string becomes UTF-8 bytes using [surrogatepass](https://docs.python.org/3/library/codecs.html#error-handlers),
    which preserves supplied code points including unpaired surrogates. None
    stays None. Result fields come from decoding the serialized JSON payload;
    query filters and diagnostic messages are encoded as supplied. This differs
    from the filesystem encoding used by ownership keys. Invalid inputs can
    raise encoding or type errors.
    """
    return value.encode("utf-8", errors="surrogatepass") if value is not None else None


def _structure(entry: dict[str, Any] | None) -> Any:
    """Copy a source entry without descriptive per-record check summaries.

    entry is a source mapping, or None; None returns None. The returned deep
    copy omits each current record's check field. [Catalog.apply()](catalog.py)
    uses it to distinguish structural changes from summary-only updates.
    Malformed input and copying errors propagate; no state is written.
    """
    value = copy.deepcopy(entry)
    if value is not None:
        for record in value["records"].values():
            record.pop("check", None)
    return value


def _time(value: Any) -> bool:
    """Return whether value is an accepted actual timestamp in [Unix seconds](https://docs.python.org/3/library/time.html#time.time).

    The accepted form is a finite nonnegative built-in int or float; booleans
    are excluded. This checks the value's form without comparing it with the
    current clock.
    """
    try:
        return type(value) in (int, float) and value >= 0 and math.isfinite(value)
    except OverflowError:
        return False


def validate_result(value: Any) -> dict[str, Any]:
    """Validate raw overall/per-phase result fields and return the same mapping.

    value must be a dictionary with string text_hash and text_hash_short fields,
    describing the block's own text. Optional accumulated_text_hash and
    accumulated_text_hash_short fields describe the complete example and must
    be strings or None. Missing accumulated digests are not inferred from the
    local digests. [BlockCheck](checks.py) explains both pairs.
    Optional overall fields are timestamp, Boolean status_ok, string fingerprint,
    checks (phase names mapped to dictionaries), and completed_checks (a list of
    strings). Missing or None legacy values remain unknown where accepted.
    A phase can contain timestamp, Boolean status_ok, integer returncode, and
    string version, cmdline, and logfile fields, with None for unknown values.
    A PROVE phase can also include the version_report string from GNATprove.
    Known timestamps must pass [_time()](catalog.py). Unknown field names or
    invalid known types raise [CatalogError](catalog.py).

    The function does not construct result objects, invent times, reconstruct
    completed phases, compare input fingerprints, or inspect logs. It accepts
    legacy string fingerprints without requiring current digest form. Storage
    serialization is separate; passing this validator alone does not authorize
    checking-result reuse.
    """
    if (not isinstance(value, dict) or
            not isinstance(value.get("text_hash"), str) or
            not isinstance(value.get("text_hash_short"), str) or
            any(value.get(name) is not None and not isinstance(value[name], str)
                for name in ("accumulated_text_hash", "accumulated_text_hash_short")) or
            value.get("status_ok") is not None and type(value["status_ok"]) is not bool or
            value.get("timestamp") is not None and not _time(value["timestamp"]) or
            value.get("fingerprint") is not None and not isinstance(value["fingerprint"], str) or
            not isinstance(value.get("checks", {}), dict) or
            value.get("completed_checks") is not None and
            (not isinstance(value["completed_checks"], list) or
             any(not isinstance(name, str) for name in value["completed_checks"]))):
        raise CatalogError("Invalid catalog checking evidence")
    diagnostics = value.get("diagnostics")
    if diagnostics is not None:
        if not isinstance(diagnostics, list):
            raise CatalogError("Invalid saved diagnostics")
        for event in diagnostics:
            if (not isinstance(event, dict) or not isinstance(event.get("message"), str)
                    or event.get("kind") not in ("error", "output", "diagnostic", "all-diagnostics")):
                raise CatalogError("Invalid saved diagnostic")
            if event["kind"] in ("diagnostic", "all-diagnostics") and (
                    type(event.get("line")) is not int or type(event.get("column")) is not int):
                raise CatalogError("Invalid saved diagnostic location")
    for name, phase in value.get("checks", {}).items():
        if (not isinstance(name, str) or not isinstance(phase, dict) or
                phase.get("timestamp") is not None and not _time(phase["timestamp"]) or
                phase.get("status_ok") is not None and type(phase["status_ok"]) is not bool or
                phase.get("returncode") is not None and type(phase["returncode"]) is not int or
                any(phase.get(field) is not None and not isinstance(phase[field], str)
                    for field in ("version", "cmdline", "logfile")) or
                "version_report" in phase and (name != "PROVE" or not isinstance(phase["version_report"], str)) or
                set(phase) - {"timestamp", "status_ok", "returncode", "version", "cmdline", "logfile", "version_report"}):
            raise CatalogError("Invalid catalog phase evidence: " + str(name))
    if set(value) - {"text_hash", "text_hash_short",
                     "accumulated_text_hash", "accumulated_text_hash_short",
                     "timestamp", "status_ok", "fingerprint",
                     "checks", "completed_checks", "diagnostics"}:
        raise CatalogError("Unknown catalog checking evidence fields")
    return value


def _check_summary(result: dict, previous: dict | None) -> dict:
    """Describe the latest outcome while retaining the last actual success."""
    timestamp = result.get("timestamp")
    fingerprint = result.get("fingerprint")
    successful = previous.get("last_successful") if previous else None
    if result.get("status_ok"):
        successful = {"timestamp": timestamp, "fingerprint": fingerprint}
    return {"timestamp": timestamp, "fingerprint": fingerprint,
            "status_ok": result.get("status_ok"), "last_successful": successful}


def reusable_times(value: dict[str, Any]) -> bool:
    """Return whether actual overall and recorded phase timestamps are available.

    Pass a result-shaped mapping, normally accepted by [validate_result()](catalog.py).
    Every recorded phase and the overall result must have a time accepted by
    [_time()](catalog.py). The predicate does not check phase completeness,
    statuses, inputs, or logs. Malformed containers can raise errors instead
    of returning False.
    """
    return _time(value.get("timestamp")) and all(
        _time(phase.get("timestamp")) for phase in value.get("checks", {}).values())


def _state_path(root: Path, name: str) -> Path:
    """Return root/.rst_pipeline/name after checking the core file location.

    root is the resolved build directory and name identifies a core state file.
    Missing state is allowed. An existing state directory and file must be
    accessible, the file must be regular, and its resolved path must remain
    inside root. Invalid, dangling, inaccessible, or escaping paths raise
    [CatalogError](catalog.py). This function creates nothing and does not
    validate file contents.
    """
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
    """Replace one JSON export using a temporary file beside path.

    value is JSON-compatible data to serialize; path's parent must already exist. The
    function returns None. Write/serialization errors propagate; an OSError removing a
    leftover temporary file is reported as a warning. This file replacement is separate
    from the database transaction.
    """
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
    """Store authoritative source entries and full results for one build root.

    root is the resolved build directory and path names its
    .rst_pipeline/catalog.sqlite3 file. Construction and queries leave missing
    state untouched. Source/project/reference keys use filesystem-encoded bytes;
    source payloads and raw results follow JSON serialization semantics. Current
    records and earlier paths retained only for cleanup are separate.

    Source generations identify loaded structural snapshots. Their private
    history survives deletion but is excluded from current-source queries and
    exports. [token()](catalog.py) binds one current reference to its source,
    generation, metadata digest, and extraction fingerprint. Writers use those
    values to reject stale updates, not to lock physical compilation or files.
    Connections are opened and closed for individual operations.
    """
    def __init__(self, build_dir: str | Path, *, busy_timeout: float = BUSY_TIMEOUT) -> None:
        """Set the build root and validate an existing catalog without writing state.

        build_dir may name an existing directory or a missing build root. Existing
        core paths must be accessible and valid. An existing database must have
        schema version 1 and the expected table columns; unsupported or unreadable
        storage raises [CatalogError](catalog.py). busy_timeout sets the SQLite lock
        wait in seconds, including the initial validation. Missing database state is valid
        and is not initialized. JSON export contents are not read as authority.
        Initial path-resolution errors can also propagate. A hot rollback journal
        can require explicit writable SQLite recovery before read-only validation
        succeeds; see the optional [recovery explanation](../../ARCHITECTURE.md#recovering-catalog-storage-and-exports).
        """
        self.root = Path(build_dir).resolve()
        self._busy_timeout = busy_timeout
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
        """Return whether path exists, including a dangling symbolic link.

        This is a path-existence predicate, not an independent validity check.
        """
        return os.path.lexists(self.path)

    @contextmanager
    def _connection(self, writable: bool = False) -> Iterator[sqlite3.Connection]:
        """Yield a validated SQLite connection and close it on every exit.

        writable=False opens read-only; True opens an existing database for writing
        and selects FULL synchronization. Neither mode creates a missing database.
        SQLite lock waiting uses the catalog's busy timeout. The yielded
        [sqlite3.Connection](https://docs.python.org/3/library/sqlite3.html#sqlite3.Connection)
        uses named rows and foreign-key enforcement. Closing an unfinished manual
        transaction rolls back its database changes. Handled SQLite, path, payload,
        and conversion failures become CatalogError; other errors can propagate.
        """
        connection: sqlite3.Connection | None = None
        try:
            path = _state_path(self.root, "catalog.sqlite3")
            connection = sqlite3.connect(path.as_uri() + ("?mode=rw" if writable else "?mode=ro"),
                                         uri=True, timeout=self._busy_timeout, isolation_level=None)
            connection.row_factory = sqlite3.Row
            connection.execute("PRAGMA foreign_keys=ON")
            if writable:
                connection.execute("PRAGMA synchronous=FULL")
            self._validate(connection)
            yield connection
        except (sqlite3.Error, OSError, TypeError, ValueError, KeyError, IndexError, OverflowError, RecursionError) as error:
            if isinstance(error, CatalogError):
                raise
            message = "Catalog operation failed: " + str(self.path) + ": " + str(error)
            if isinstance(error, sqlite3.OperationalError):
                name = getattr(error, "sqlite_errorname", None)
                if ((name and name.startswith("SQLITE_BUSY")) or
                        (name is None and error.args == ("database is locked",))):
                    raise CatalogBusyError(message) from error
            raise CatalogError(message) from error
        finally:
            if connection is not None:
                connection.close()

    def _validate(self, connection: sqlite3.Connection) -> None:
        """Require schema version 1 and the expected columns on connection.

        The method returns None or raises CatalogError/SQLite errors for unsupported
        storage. It queries table shape without checking every stored payload or
        performing a full database integrity check.
        """
        if connection.execute("PRAGMA user_version").fetchone()[0] != SCHEMA:
            raise CatalogError("Unsupported catalog schema: " + str(self.path))
        for statement in (
                "SELECT source,payload,generation FROM sources LIMIT 0",
                "SELECT source,generation FROM source_generations LIMIT 0",
                "SELECT reference,source,project,payload,fingerprint,metadata_hash FROM records LIMIT 0",
                "SELECT source,reference,payload FROM retained LIMIT 0",
                "SELECT reference,generation,metadata_hash,payload,fingerprint,status_ok,timestamp FROM results LIMIT 0",
                "SELECT reference,name,version,status_ok,timestamp,returncode,cmdline,logfile FROM phases LIMIT 0",
                "SELECT reference,message FROM discovery_errors LIMIT 0"):
            connection.execute(statement)

    @contextmanager
    def _writer(self, *, timeout: float = BUSY_TIMEOUT) -> Iterator[None]:
        """Hold the local catalog writer lock until the caller's body exits.

        The context manager creates the state directory and lock file when needed,
        then attempts an exclusive advisory [flock](https://docs.python.org/3/library/fcntl.html#fcntl.flock)
        for at most timeout seconds. It yields None and closes its descriptor
        on exit. A lock timeout raises CatalogBusyError; file-open and other errors can
        also propagate. SQLite has a separate bounded busy wait, so this lock budget
        is not a deadline for the whole operation or a lock around compiler work.
        """
        lock = _state_path(self.root, "catalog.lock")
        lock.parent.mkdir(parents=True, exist_ok=True)
        descriptor = os.open(lock, os.O_CREAT | os.O_RDWR, 0o600)
        try:
            deadline = time.monotonic() + timeout
            while True:
                try:
                    fcntl.flock(descriptor, fcntl.LOCK_EX | fcntl.LOCK_NB)
                    break
                except BlockingIOError as error:
                    if time.monotonic() >= deadline:
                        raise CatalogBusyError("Catalog writer lock timed out: " + str(lock)) from error
                    time.sleep(0.01)
            yield
        except OSError as error:
            raise CatalogError("Catalog writer failed: " + str(error)) from error
        finally:
            os.close(descriptor)

    def _reference(self, reference: str) -> str:
        """Resolve reference within root and return its relative forward-slash path.

        Absolute and relative metadata paths are resolved with symbolic links.
        A resolved path outside root raises CatalogError; resolution errors can
        propagate. This function does not read the metadata file.
        """
        path = (self.root / reference).resolve()
        if not path.is_relative_to(self.root):
            raise CatalogError("Catalog record escapes the build directory: " + reference)
        return path.relative_to(self.root).as_posix()

    def source_names(self) -> list[str]:
        """Return current source names ordered by encoded filesystem key.

        Deleted-source generation history is excluded. The method returns an empty list
        if no catalog exists; existing storage errors propagate. Source payloads are not
        loaded.
        """
        if not self.exists:
            return []
        with self._connection() as connection:
            return [_name(row[0]) for row in connection.execute("SELECT source FROM sources ORDER BY source")]

    def sources(self, names: list[str] | None = None) -> tuple[dict[str, Any], dict[str, int]]:
        """Return detached source entries and their generation numbers.

        names supplies normalized absolute source keys for indexed lookups. None reads
        all current sources; [] reads none. The returned tuple contains two dictionaries
        keyed by source: full source entries and positive integer generations. Missing
        or deleted sources are omitted, even when private generation history remains;
        recreation assigns a later generation. The method returns two empty mappings if
        no catalog exists. Editing these snapshots does not save them. Storage/JSON
        errors propagate from the read.
        """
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
        """Return current record rows selected by reference or project subtree.

        references supplies metadata paths to resolve inside root. When it is not None
        it takes precedence over project filters. projects supplies literal project
        names, with dotted names selecting nested project directories. None for both
        reads all current records. An empty list for either filter returns no rows, even
        if the other filter is nonempty.

        The result maps relative resolved references to dictionaries with source (the
        owning document name) and record (the full source-inventory row). Cleanup-only
        rows are excluded. Payloads are validated as source records; path, payload, and
        storage errors propagate rather than scanning JSON exports. The method returns
        an empty mapping if no catalog exists.
        """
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
                    validate_sources({source: {"source_hash": None, "complete": False,
                                               "records": records,
                                               "projects": project_fingerprints(records)}})
                    values[reference] = {"source": source, "record": record}
        return values

    def token(self, reference: str) -> dict[str, Any] | None:
        """Return the current identity needed to publish a result for reference.

        reference is resolved inside root. A current row returns a mapping with source,
        generation, metadata_hash, and fingerprint. The last field is the extraction
        record fingerprint, separate from checking-input identity. The method returns
        None if no catalog exists or the reference has no current record. Storage/path
        errors propagate. A source recreated after deletion receives a later generation,
        so identical metadata does not restore an old token.
        """
        if not self.exists:
            return None
        with self._connection() as connection:
            row = connection.execute(
                "SELECT r.source,s.generation,r.metadata_hash,r.fingerprint FROM records r "
                "JOIN sources s ON s.source=r.source WHERE r.reference=?",
                (_key(self._reference(reference)),)).fetchone()
            return ({"source": _name(row["source"]), "generation": row["generation"],
                     "metadata_hash": row["metadata_hash"], "fingerprint": row["fingerprint"]}
                    if row is not None else None)

    def result(self, reference: str) -> dict[str, Any] | None:
        """Return raw full checking evidence for a current reference, or None.

        reference is resolved inside root. The method returns None if the catalog does
        not exist or the current record has no saved result. A saved result whose
        generation or metadata digest no longer matches current ownership raises
        CatalogError. The returned mapping follows [validate_result()](catalog.py), with
        checks containing raw phase dictionaries. Unknown or omitted legacy fields
        remain unknown; no result constructor or JSON-export fallback is used.
        Read/validation errors propagate.
        """
        if not self.exists:
            return None
        with self._connection() as connection:
            row = connection.execute(
                "SELECT e.payload,e.generation,e.metadata_hash,s.generation AS current_generation,"
                "r.metadata_hash AS current_metadata FROM results e "
                "JOIN records r ON r.reference=e.reference JOIN sources s ON s.source=r.source "
                "WHERE e.reference=?", (_key(self._reference(reference)),)).fetchone()
            if row is None:
                return None
            if (row["generation"] != row["current_generation"] or
                    row["metadata_hash"] != row["current_metadata"]):
                raise CatalogError("Catalog evidence belongs to a retired record")
            return validate_result(json.loads(row["payload"]))

    def _chapter_results(self, connection, source):
        """Read one extraction generation and all its current, durable results."""
        key = _key(source)
        row = connection.execute(
            "SELECT generation, payload FROM sources WHERE source=?", (key,)).fetchone()
        if row is None or not json.loads(row["payload"])["complete"]:
            return None
        generation = row["generation"]
        members = {}
        evidence = hashlib.sha512(str(generation).encode())
        for member in connection.execute(
                "SELECT r.reference, r.metadata_hash, e.generation, e.metadata_hash AS checked_metadata,"
                " e.payload,json_extract(r.payload,'$.check') AS summary"
                " FROM records r LEFT JOIN results e ON e.reference=r.reference"
                " WHERE r.source=? AND json_extract(r.payload,'$.block.active')=1 ORDER BY r.reference", (key,)):
            raw = member["payload"]
            if raw is not None and (member["generation"] != generation or
                                    member["checked_metadata"] != member["metadata_hash"]):
                raise CatalogError("Catalog evidence belongs to a retired record")
            reference = _name(member["reference"])
            result = validate_result(json.loads(raw)) if raw is not None else None
            # Re-extraction can retain a block's result but clear its descriptive
            # summary. Let ordinary result publication restore that summary.
            summary = json.loads(member["summary"]) if member["summary"] else None
            summarized = result is not None and summary == _check_summary(result, summary)
            members[reference] = (member["metadata_hash"], result if summarized else None)
            evidence.update(_json([reference, member["metadata_hash"], raw, summarized]).encode())
        return evidence.hexdigest(), members

    def chapter_results(self, source):
        """Read a consistent snapshot and its last fully checked input signature."""
        with self._connection() as connection:
            connection.execute("BEGIN")
            snapshot = self._chapter_results(connection, source)
            if snapshot is None:
                return None
            receipt = None
            if connection.execute("SELECT 1 FROM sqlite_master WHERE type='table' AND name='checked_sources'").fetchone():
                receipt = connection.execute(
                    "SELECT inputs FROM checked_sources WHERE source=? AND evidence=?",
                    (_key(source), snapshot[0])).fetchone()
            return snapshot[0], snapshot[1], receipt[0] if receipt else None

    def set_chapter_complete(self, source: str, evidence: str, inputs: str | None) -> None:
        """Save completion only for the exact results verified by the checker."""
        with self._writer(), self._connection(writable=True) as connection:
            connection.execute("BEGIN IMMEDIATE")
            snapshot = self._chapter_results(connection, source)
            if snapshot is None or snapshot[0] != evidence:
                raise ConflictError("Chapter changed during checking: " + source)
            # Additive storage also works with previously created version-one catalogs.
            connection.execute("CREATE TABLE IF NOT EXISTS checked_sources("
                               "source BLOB PRIMARY KEY REFERENCES sources(source) ON DELETE CASCADE,"
                               "evidence TEXT NOT NULL,inputs TEXT NOT NULL)")
            if inputs is None:
                connection.execute("DELETE FROM checked_sources WHERE source=?", (_key(source),))
            else:
                connection.execute("INSERT OR REPLACE INTO checked_sources VALUES(?,?,?)",
                                   (_key(source), evidence, inputs))
            connection.execute("COMMIT")

    def query_results(self, status_ok: bool | None = None, phase: str | None = None,
                      version: str | None = None, before: float | None = None) -> list[dict[str, Any]]:
        """Return saved raw results in reference order with optional filters.

        status_ok filters the overall Boolean outcome. phase and version require one
        recorded phase matching both supplied strings, regardless of whether that phase
        passed. Filters use strings decoded from the serialized raw result, including
        JSON surrogate-pair decoding. before is a Unix-seconds cutoff: matching overall
        times are strictly earlier, and unknown times are also included. None leaves the
        corresponding filter unrestricted.

        Each returned row has reference and result fields; result is the raw mapping
        accepted by [validate_result()](catalog.py). The method returns an empty list if
        no catalog exists. These queries do not establish complete reuse validity,
        current tool identity, or log availability. Storage/payload errors propagate.
        """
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
        """Return current references lacking a recorded phase/version pair.

        phase and version are exact strings from decoded raw results. A matching failed
        phase still counts as recorded. The returned list follows encoded reference
        order; the method returns an empty list if no catalog exists. Storage errors
        propagate. The query does not decide whether a whole check is fresh or
        successful.
        """
        if not self.exists:
            return []
        with self._connection() as connection:
            return [_name(row[0]) for row in connection.execute(
                "SELECT r.reference FROM records r WHERE NOT EXISTS "
                "(SELECT 1 FROM phases p WHERE p.reference=r.reference AND p.name=? AND p.version=?) "
                "ORDER BY r.reference", (_projection(phase), _projection(version)))]

    def errors(self, references: list[str] | None = None,
               projects: list[str] | None = None) -> dict[str, str]:
        """Return saved first-use adoption errors within reference or project scope.

        Filter meaning, precedence, and empty-list behavior match
        [records()](catalog.py). The returned mapping associates references with
        diagnostic strings. Errors can remain visible even though no current record was
        adopted, and removing the older file alone does not erase them. Message code
        points are preserved; invalid stored message bytes raise CatalogError. The
        method returns an empty mapping if no catalog exists; path and storage errors
        can also propagate.
        """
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
        """Create the version-1 tables, lookup indexes, and source-generation history.

        connection is the newly initialized database inside a transaction. The
        method returns None; SQLite failures propagate to its initializing caller.
        """
        for statement in (
                "CREATE TABLE source_generations(source BLOB PRIMARY KEY,generation INTEGER NOT NULL CHECK(generation>0 AND typeof(generation)='integer'))",
                "CREATE TABLE sources(source BLOB PRIMARY KEY,payload TEXT NOT NULL,generation INTEGER NOT NULL CHECK(generation>0 AND typeof(generation)='integer'))",
                "CREATE TABLE records(reference BLOB PRIMARY KEY,source BLOB NOT NULL REFERENCES sources(source) ON DELETE CASCADE,project BLOB NOT NULL,payload TEXT NOT NULL,fingerprint TEXT NOT NULL,metadata_hash TEXT NOT NULL)",
                "CREATE INDEX records_source ON records(source)",
                "CREATE INDEX records_project ON records(project)",
                "CREATE TABLE retained(source BLOB NOT NULL REFERENCES sources(source) ON DELETE CASCADE,reference BLOB NOT NULL,payload TEXT NOT NULL,PRIMARY KEY(source,reference))",
                "CREATE TABLE results(reference BLOB PRIMARY KEY REFERENCES records(reference) ON DELETE CASCADE,generation INTEGER NOT NULL,metadata_hash TEXT NOT NULL,payload TEXT NOT NULL,fingerprint BLOB,status_ok INTEGER,timestamp REAL)",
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
        """Write one source entry and its record rows inside an existing transaction.

        connection supplies the writable database connection, source is the source
        entry's key, and entry supplies its validated fields. generation is the assigned
        positive counter. The method preserves the highest generation independently of
        current ownership. It rejects a reference already belonging to another source
        and incompatible aliases. It replaces current and retained rows and clears
        adoption errors for newly captured references.

        Full result evidence survives when a record's extraction fingerprint is
        unchanged, and is rebound to the assigned generation and metadata digest. A
        changed fingerprint deletes that evidence. This differs from the caller's
        separate rule for carrying descriptive summaries forward. The method does not
        commit, export JSON, or inspect physical files. It returns None;
        validation/serialization/storage errors propagate within the transaction.
        """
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
                               "metadata_hash=excluded.metadata_hash",
                               (key, source_key, _key(record["block"]["project"]), _json(record),
                                record["fingerprint"], record["metadata_hash"]))
            if old.get(key) == record["fingerprint"]:
                connection.execute("UPDATE results SET generation=?,metadata_hash=? WHERE reference=?",
                                   (generation, record["metadata_hash"], key))
            else:
                connection.execute("DELETE FROM results WHERE reference=?", (key,))
            connection.execute("DELETE FROM discovery_errors WHERE reference=?", (key,))
        connection.execute("DELETE FROM retained WHERE source=?", (source_key,))
        for reference, record in entry.get("retained_records", {}).items():
            connection.execute("INSERT INTO retained VALUES(?,?,?)", (source_key, _key(reference), _json(record)))

    def _result(self, connection: sqlite3.Connection, reference: str,
                value: dict[str, Any], generation: int, metadata: str) -> bool:
        """Store a raw result and its query fields inside the caller's transaction.

        reference identifies the current metadata row; value supplies validated raw
        result fields; generation and metadata bind it to that row's owner. The
        method returns True if the serialized payload changed and False if it was
        identical. It records overall and phase query fields from decoding that
        payload so string filters agree with returned results. Missing legacy fields
        are not synthesized. It does not commit or write exports; validation and
        storage errors propagate.
        """
        validate_result(value)
        key = _key(self._reference(reference))
        payload = _json(value)
        value = json.loads(payload)
        old = connection.execute("SELECT payload FROM results WHERE reference=?", (key,)).fetchone()
        if old is not None and old[0] == payload:
            return False
        connection.execute("INSERT INTO results VALUES(?,?,?,?,?,?,?) ON CONFLICT(reference) DO UPDATE SET "
                           "generation=excluded.generation,metadata_hash=excluded.metadata_hash,payload=excluded.payload,"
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
        """Build a missing catalog privately and publish the completed database.

        The caller holds the writer lock. sources supplies source entries, results
        maps matching record references to raw results, and errors maps older
        references to diagnostic messages. The method commits these source entries, results, and errors
        in a temporary database before replacing path with that file. An existing catalog
        is unchanged. This method writes no JSON exports. Handled failures become
        CatalogError; cleanup of leftover database/journal files can warn.
        """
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
                row = connection.execute("SELECT metadata_hash FROM records WHERE reference=?",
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
        """Import first-use state only if the catalog is missing.

        sources must pass [inventory.validate_sources()](inventory.py). Optional results maps current
        record references to raw evidence; errors maps older references to discovery
        messages. Both default to empty mappings. The method validates sources,
        serializes writers, publishes a completed initial database, then exports
        inventory JSON. Existing catalogs are not replaced or reimported.

        Returns None. Validation/storage errors propagate. ExportError means the
        initial database committed but its inventory export failed. This method
        neither scans files nor invents result times; the caller supplies adoption
        data gathered from older output.
        """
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

    def _export_inventory(self, *, if_changed: bool = False) -> None:
        """Write inventory JSON from the catalog's current source entries.

        With if_changed, keep an existing export that already has these contents.
        Replace a missing export from the catalog. Warn before replacing invalid
        JSON. Other read, path, serialization, and file-write errors propagate.
        """
        sources, _ = self.sources()
        path = _state_path(self.root, "inventory.json")
        value = {"schema": 1, "sources": sources}
        if if_changed:
            try:
                if json.loads(path.read_text(encoding="utf-8")) == value:
                    return
            except FileNotFoundError:
                pass
            except (UnicodeError, json.JSONDecodeError) as error:
                fmt_utils.warning(str(path), "Regenerating invalid inventory JSON: " + str(error))
        _atomic_json(path, value)

    def apply(self, changes: dict[str, dict[str, Any] | None], baseline: dict[str, Any],
              generations: dict[str, int], initial_sources: dict[str, Any],
              initial_results: dict[str, Any], initial_errors: dict[str, str],
              before_commit: Callable[[], None] | None = None) -> None:
        """Commit source changes after comparing them with the caller's loaded state.

        Args:
            changes (dict): Normalized source keys mapped to replacement entries, or
                None to delete current ownership.
            baseline (dict): Detached source entries previously read by the caller.
            generations (dict[str, int]): Their counters from [sources()](catalog.py);
                sources absent from the loaded state have no counter.
            initial_sources (dict): Source entries to adopt only if no catalog exists.
            initial_results (dict): Matching raw results for that first-use adoption.
            initial_errors (dict): Older-record diagnostic messages for adoption.
            before_commit (Callable, optional): No-argument callback after all requested
                guards succeed, while the writer lock and transaction remain held. A
                conflict skips it. Defaults to None.

        The method checks loaded generations and, for an absent loaded generation,
        expected source structure. It preserves unrelated concurrent source updates. A
        stale loaded generation raises ConflictError. For a record present in both the
        loaded and current entries, the method also rejects a requested summary change
        when the current summary differs from the baseline. This applies even when the
        two changed summaries are equal. If the caller leaves a summary unchanged, the
        method can merge compatible current summary data into the requested source
        update. Structural changes advance source generations; summary-only changes do
        not. Deletion retains private counter history so recreation uses a later number.

        Returns None after commit and inventory export. First-use adoption can publish
        its initial database before the requested-change transaction begins. A later
        conflict or callback failure therefore does not undo that initialization.
        Callback errors abort requested database changes, but external callback effects
        are not reversed, including if a later commit fails. ExportError means the
        requested changes committed before export failed. Validation, callback, and
        storage errors propagate; this operation does not roll back physical output.
        """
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
                                    record["metadata_hash"] == saved["metadata_hash"]):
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
                expected_result: dict[str, Any] | None = None, *,
                export_inventory: bool = True) -> None:
        """Commit a full result and summary for the occurrence identified before checking.

        reference resolves inside root. result is raw overall/per-phase evidence.
        token is the mapping captured by [token()](catalog.py) at the start of the
        check. current_fingerprint is the caller's checking-input digest, or None
        when unavailable; it must equal the result fingerprint. A known digest must
        be 128 lowercase hexadecimal characters. A Boolean overall status and an
        actual accepted overall timestamp are required. Invalid evidence or identity
        raises CatalogError before publication.

        With expected_result, reuse must supply exactly that serialized raw payload,
        including field types, and the stored result must still match it inside the
        transaction. None omits that comparison for fresh publication. A changed or
        deleted result raises ConflictError. The current owner token and actual
        metadata bytes must also match; replaced/deleted ownership or changed metadata
        raises ConflictError before committing the result.

        Returns None. Full phases and the descriptive source summary commit together.
        Unchanged raw evidence is not rewritten, though a summary can still update.
        Changed JSON exports are written afterward; ExportError leaves committed
        catalog state in place. Storage errors also propagate. This method neither
        recomputes the checking inputs nor locks compiler execution or physical files.
        With export_inventory=False, the caller refreshes inventory.json later via
        [refresh_inventory_export()](catalog.py). The writer wait uses the longer
        parallel publication budget. Result JSON is still exported.
        """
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
        timeout = BUSY_TIMEOUT if export_inventory else PARALLEL_CHECK_TIMEOUT
        with self._writer(timeout=timeout):
            with self._connection(writable=True) as connection:
                connection.execute("BEGIN IMMEDIATE")
                row = connection.execute(
                    "SELECT r.source,r.fingerprint,r.metadata_hash,s.payload,s.generation FROM records r "
                    "JOIN sources s ON s.source=r.source WHERE r.reference=?", (_key(reference),)).fetchone()
                actual = ({"source": _name(row["source"]), "generation": row["generation"],
                           "metadata_hash": row["metadata_hash"], "fingerprint": row["fingerprint"]}
                          if row is not None else None)
                if actual != token or row is None:
                    raise ConflictError("Checked occurrence was replaced or removed: " + reference)
                metadata = hashlib.sha512((self.root / reference).read_bytes()).hexdigest()
                if metadata != row["metadata_hash"]:
                    raise ConflictError("Checked metadata changed: " + reference)
                if expected_result is not None:
                    saved = connection.execute("SELECT payload FROM results WHERE reference=?",
                                               (_key(reference),)).fetchone()
                    if saved is None or saved["payload"] != _json(expected_result):
                        raise ConflictError("Reused checking evidence changed concurrently: " + reference)
                entry = json.loads(row["payload"])
                summary_changed = False
                selected = None
                for name, record in entry["records"].items():
                    # Aliases of the checked record have the same metadata digest.
                    # Filter by it before resolving paths while holding the writer lock.
                    if record.get("metadata_hash") != metadata or self._reference(name) != reference:
                        continue
                    if selected is None:
                        selected = record
                    previous = record.get("check")
                    summary = _check_summary(result, previous)
                    if previous != summary:
                        summary_changed = True
                        record["check"] = summary
                if selected is None:
                    raise CatalogError("Missing checking record in source entry: " + reference)
                changed = self._result(connection, reference, result, row["generation"], metadata)
                if summary_changed:
                    connection.execute("UPDATE sources SET payload=? WHERE source=?", (_json(entry), row["source"]))
                    connection.execute("UPDATE records SET payload=? WHERE reference=?", (_json(selected), _key(reference)))
                connection.execute("COMMIT")
            try:
                if summary_changed and export_inventory:
                    self._export_inventory()
                if changed:
                    _atomic_json((self.root / reference).parent / "block_checks.json", result)
            except (OSError, ValueError, TypeError) as error:
                raise ExportError("Catalog committed; checking export failed; regenerate exports: " + str(error)) from error

    def refresh_inventory_export(self) -> None:
        """Bring inventory.json up to date after parallel checking.

        Read and export the latest source entries under the writer lock. Keep
        an up-to-date export untouched. A missing catalog needs no export.
        Storage and export errors propagate without undoing committed results.
        """
        if self.exists:
            with self._writer():
                self._export_inventory(if_changed=True)

    def regenerate_exports(self) -> None:
        """Rewrite inventory and result JSON from an existing catalog's raw state.

        The method holds the writer lock, replaces inventory JSON, then writes result
        exports. It returns None without rechecking code, changing saved timestamps,
        rebuilding phase inventories, or recreating source, metadata, or log files.
        A missing catalog raises CatalogError before state or exports are created.
        Read/validation/write errors propagate and can leave some exports already
        rewritten. Older JSON is not imported as recovery.
        """
        if not self.exists:
            raise CatalogError("Cannot regenerate exports without an existing catalog: " + str(self.path))
        with self._writer():
            self._export_inventory()
            with self._connection() as connection:
                values = [(_name(row[0]), validate_result(json.loads(row[1])))
                          for row in connection.execute("SELECT reference,payload FROM results ORDER BY reference")]
            for reference, value in values:
                _atomic_json((self.root / reference).parent / "block_checks.json", value)


def locate(metadata: str | Path, *, parallel_root: Path | None = None) -> Catalog | None:
    """Find the nearest ancestor catalog for a block metadata path.

    metadata is resolved to an absolute path. The function validates encountered
    state locations while walking its ancestors and returns the first existing
    [Catalog](catalog.py), or None if none exists. Inventory JSON alone does not
    establish a catalog. Path/storage errors propagate; missing state is neither
    initialized nor written. When parallel_root matches the resolved catalog root,
    its SQLite connections use the parallel checking timeout. Opening that
    catalog retries transient lock failures.
    """
    path = Path(metadata).resolve()
    for root in path.parents:
        if not os.path.lexists(root / STATE_DIRECTORY):
            continue
        if root == parallel_root:
            store = retry_busy(path, lambda: Catalog(root, busy_timeout=PARALLEL_CHECK_TIMEOUT))
        else:
            store = Catalog(root)
        if store.exists:
            return store
    return None


if __name__ == "__main__":  # pragma: no cover
    import argparse
    parser = argparse.ArgumentParser(prog="python -m rst_code_example_pipeline.catalog")
    parser.add_argument("--build-dir", "-B", required=True,
                        help="Build root containing the existing canonical catalog")
    parser.add_argument("--export", action="store_true", required=True,
                        help="Regenerate inventory and result JSON without rechecking code")
    arguments = parser.parse_args()
    try:
        Catalog(arguments.build_dir).regenerate_exports()
    except (CatalogError, OSError) as error:
        parser.exit(1, str(error) + "\n")
