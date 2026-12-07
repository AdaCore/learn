"""Report actual lock contention while attempting an inventory save."""

import json
import sys
from rst_code_example_pipeline import catalog, inventory

store = inventory.Inventory(sys.argv[1])
store.sources[sys.argv[2]]["complete"] = False
original = catalog.fcntl.flock
observed = False


def observe(descriptor, operation):
    global observed
    try:
        return original(descriptor, operation)
    except BlockingIOError:
        if not observed:
            print(json.dumps({"event": "contended"}), flush=True)
            observed = True
        raise


catalog.fcntl.flock = observe
try:
    store.save()
    print(json.dumps({"event": "saved"}), flush=True)
except catalog.CatalogError as error:
    print(json.dumps({"event": "error", "message": str(error)}), flush=True)
    raise SystemExit(1)
