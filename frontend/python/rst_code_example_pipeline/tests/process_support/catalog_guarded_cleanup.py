"""Attempt stale cleanup after a source owner has advanced."""

import json
import sys
from rst_code_example_pipeline import catalog, inventory

store = inventory.Inventory(sys.argv[1])
source, operation = sys.argv[2:]
print(json.dumps({"event": "ready"}), flush=True)
assert sys.stdin.readline().strip() == "save"
try:
    if operation == "remove":
        store.remove_source(source)
    else:
        store.replace_source(
            source, inventory.digest(open(source, "rb").read()), [], True
        )
except catalog.ConflictError as error:
    print(json.dumps({"event": "retired", "message": str(error)}), flush=True)
else:
    print(json.dumps({"event": "accepted"}), flush=True)
