"""Leave a real SQLite rollback journal with uncommitted spilled pages."""

import json
import sqlite3
import sys
from pathlib import Path

path = Path(sys.argv[1])
connection = sqlite3.connect(path, isolation_level=None)
try:
    connection.execute("PRAGMA synchronous=FULL")
    connection.execute("PRAGMA cache_size=1")
    connection.execute("PRAGMA cache_spill=ON")
    connection.execute("CREATE TABLE crash_spill(id INTEGER PRIMARY KEY,data BLOB)")
    connection.execute("BEGIN IMMEDIATE")
    connection.executemany(
        "INSERT INTO crash_spill VALUES (?,?)", [(i, b"A" * 8192) for i in range(128)]
    )
    connection.execute("COMMIT")
    connection.execute("BEGIN IMMEDIATE")
    connection.execute("UPDATE crash_spill SET data=?", (b"B" * 8192,))
    journal = path.with_name(path.name + "-journal")
    print(
        json.dumps(
            {
                "event": "spilled",
                "bytes": journal.stat().st_size,
                "magic": journal.read_bytes()[:8].hex(),
            }
        ),
        flush=True,
    )
    sys.stdin.readline()
finally:
    connection.close()
