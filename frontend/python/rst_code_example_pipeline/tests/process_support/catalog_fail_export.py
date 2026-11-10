"""Deny the checking export after its canonical result commits."""

import sys
from rst_code_example_pipeline import catalog

original = catalog._atomic_json


def fail_result(path, value):
    if path.name == "block_checks.json":
        raise OSError("checking export denied")
    return original(path, value)


catalog._atomic_json = fail_result
from rst_code_example_pipeline.cli.check_block import main

main()
