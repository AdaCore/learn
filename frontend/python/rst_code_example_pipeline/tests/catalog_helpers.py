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
