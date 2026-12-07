"""Pause an inventory snapshot until another process publishes changes."""

import json
import sys
from rst_code_example_pipeline import catalog, inventory

options = json.loads(sys.argv[2])
try:
    store = inventory.Inventory(sys.argv[1])
    print(json.dumps({"event": "ready", "sources": sorted(store.sources)}), flush=True)
    assert sys.stdin.readline().strip() == "save"
    source = options["source"]
    if options["operation"] == "update":
        store.sources[source]["complete"] = False
    elif options["operation"] == "digest":
        store.sources[source]["source_hash"] = "d" * 128
    elif options["operation"] == "delete":
        store.sources.pop(source)
    elif options["operation"] == "insert":
        store.sources[source] = options["entry"]
    elif options["operation"] != "noop":
        raise AssertionError(options)
    store.save()
    print(json.dumps({"event": "saved"}), flush=True)
except catalog.CatalogError as error:
    print(
        json.dumps(
            {"event": "error", "kind": type(error).__name__, "message": str(error)}
        ),
        flush=True,
    )
    raise SystemExit(1)
