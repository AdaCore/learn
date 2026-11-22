"""Attempt a save using a snapshot or checking session from an earlier owner."""

import json
import sys
from functools import partial
from rst_code_example_pipeline import catalog, inventory

root, source, metadata, operation = sys.argv[1:]
if operation == "snapshot":
    snapshot = inventory.Inventory(root)
    snapshot.sources[source]["complete"] = False
    save = snapshot.save
else:
    session = inventory.CheckSession(metadata)
    value = session.load()
    assert value is not None
    save = partial(session.save, value, value.fingerprint)
print(json.dumps({"event": "ready"}), flush=True)
assert sys.stdin.readline().strip() == "save"
try:
    save()
except catalog.ConflictError as error:
    print(json.dumps({"event": "retired", "message": str(error)}), flush=True)
else:
    print(json.dumps({"event": "accepted"}), flush=True)
