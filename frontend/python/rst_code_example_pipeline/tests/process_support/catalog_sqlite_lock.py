"""Hold a SQLite write transaction while another writer attempts to save."""

import json
import sqlite3
import sys

connection = sqlite3.connect(sys.argv[1], isolation_level=None)
try:
    connection.execute("BEGIN IMMEDIATE")
    print(json.dumps({"event": "holding"}), flush=True)
    assert sys.stdin.readline().strip() == "release"
    connection.execute("ROLLBACK")
    print(json.dumps({"event": "released"}), flush=True)
finally:
    connection.close()
