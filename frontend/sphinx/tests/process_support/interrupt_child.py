"""Become ready only after ignoring TERM, then wait for an owned-group kill."""

import os
from pathlib import Path
import signal
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))

from interrupt_support import publish


def main():
    signal.signal(signal.SIGTERM, signal.SIG_IGN)
    publish(Path(sys.argv[1]), {"pid": os.getpid(), "group": os.getpgrp()})

    while True:
        signal.pause()


if __name__ == "__main__":
    main()
