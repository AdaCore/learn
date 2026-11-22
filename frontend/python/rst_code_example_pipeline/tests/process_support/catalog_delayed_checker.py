"""Pause a real completed check immediately before canonical publication."""

import os
import sys
from rst_code_example_pipeline import catalog

ready = int(sys.argv.pop(1))
release = int(sys.argv.pop(1))
original = catalog.Catalog.publish


def paused(self, reference, result, token, current_fingerprint, expected_result=None):
    os.write(ready, b"finished-tools\n")
    assert os.read(release, 1) == b"!"
    return original(
        self,
        reference,
        result,
        token,
        current_fingerprint,
        expected_result=expected_result,
    )


catalog.Catalog.publish = paused
from rst_code_example_pipeline.cli.check_block import main

main()
