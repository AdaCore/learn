#!/usr/bin/env python3
"""Record splitting calls and delegate to the configured installed chopper."""

import json
import os
from pathlib import Path
import sys


def main():
    if sys.argv[1:] != ["--version"]:
        counter = Path(os.environ["PIPELINE_TEST_CHOPPER_CALLS"])
        with counter.open("a") as output:
            output.write(json.dumps(sys.argv[1:]) + "\n")

    chopper = os.environ["PIPELINE_TEST_REAL_CHOPPER"]
    os.execv(chopper, [chopper, *sys.argv[1:]])


if __name__ == "__main__":
    main()
