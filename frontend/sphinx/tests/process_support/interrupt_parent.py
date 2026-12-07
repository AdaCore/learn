"""Start a TERM-resistant descendant which does not retain our output pipes."""

import os
from pathlib import Path
import subprocess
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))

from interrupt_support import (
    ACTOR_TIMEOUT,
    CHILD_READY_FILE,
    TREE_FILE,
    WORKERS,
    publish,
)


def main():
    directory = Path(sys.argv[1])
    child = subprocess.Popen(
        [
            sys.executable,
            str(WORKERS / "interrupt_child.py"),
            str(directory / CHILD_READY_FILE),
        ],
        stdin=subprocess.DEVNULL,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    publish(
        directory / TREE_FILE,
        {"leader": os.getpid(), "child": child.pid, "group": os.getpgrp()},
    )
    child.wait(timeout=ACTOR_TIMEOUT)


if __name__ == "__main__":
    main()
