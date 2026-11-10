"""Write deliberately damaged raw result fixtures without normalizing them."""

import json
import os
import sqlite3

from rst_code_example_pipeline import catalog


def replace_saved_result(block_record, value):
    """Replace canonical evidence for an extracted block with exactly value.

    Public record writers repair the completed-phase list. These tests need
    malformed raw evidence, so write the row directly and verify its identity.
    """
    store = catalog.locate(block_record)
    assert store is not None, "the extracted fixture must have a catalog"
    reference = block_record.relative_to(store.root).as_posix()

    with sqlite3.connect(store.path) as connection:
        cursor = connection.execute(
            "UPDATE results SET payload=? WHERE reference=?",
            (json.dumps(value), os.fsencode(reference)),
        )
        assert cursor.rowcount == 1


def replace_result_payload(store, reference, value):
    """Change a named raw canonical result without repairing invalid evidence."""
    with sqlite3.connect(store.path) as connection:
        cursor = connection.execute(
            "UPDATE results SET payload=? WHERE reference=?",
            (json.dumps(value), os.fsencode(reference)),
        )
        assert cursor.rowcount == 1


def legacy_store(store, excluded_sources=()):
    """Materialize the documented v1 inventory format without catalog authority.

    This keeps the exact source entries and physical outputs selected by the
    scenario. It does not manufacture an older block by deleting modern fields.
    """
    import copy

    from rst_code_example_pipeline import inventory

    sources = copy.deepcopy(store.sources)
    for source in excluded_sources:
        sources.pop(str(source), None)

    for suffix in ("", "-journal", "-wal", "-shm"):
        store.catalog_path.with_name(store.catalog_path.name + suffix).unlink(
            missing_ok=True
        )
    store.catalog_path.with_name("catalog.lock").unlink(missing_ok=True)
    store.path.write_text(json.dumps({"schema": 1, "sources": sources}))

    assert not store.catalog_path.exists()
    return inventory.Inventory(store.root)
