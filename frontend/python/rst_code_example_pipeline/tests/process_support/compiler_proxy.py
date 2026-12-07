#!/usr/bin/env python3
"""Report a controlled version, then delegate compilation to the real compiler."""

import os
from pathlib import Path
import sys


def main():
    if sys.argv[1:] == ["--version"]:
        version = Path(os.environ["PIPELINE_TEST_COMPILER_VERSION_FILE"])
        sys.stdout.write(version.read_text())
        return

    calls = Path(os.environ["PIPELINE_TEST_COMPILER_CALLS_FILE"])
    with calls.open("a") as output:
        output.write("compile\n")

    compiler = os.environ["PIPELINE_TEST_REAL_COMPILER"]
    os.execv(compiler, [compiler, *sys.argv[1:]])


if __name__ == "__main__":
    main()
