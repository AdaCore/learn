#!/usr/bin/env python3
"""Count actual compilation while delegating every command to installed GCC."""

import os
from pathlib import Path
import sys

if sys.argv[1:] != ["--version"] and "-E" not in sys.argv[1:]:
    counter = Path(os.environ["PIPELINE_TEST_COMPILER_CALLS_FILE"])
    with counter.open("a") as output:
        output.write("compile\n")

compiler = os.environ["PIPELINE_TEST_REAL_COMPILER"]
os.execv(compiler, [compiler, *sys.argv[1:]])
