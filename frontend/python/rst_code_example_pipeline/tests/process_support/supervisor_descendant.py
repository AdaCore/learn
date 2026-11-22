"""Publish a child PID and optionally ignore TERM while recording heartbeats."""

import os
from pathlib import Path
import signal
import sys
import time

directory = Path(sys.argv[1])
resistant = sys.argv[2] == "resistant"

if resistant:
    signal.signal(signal.SIGTERM, signal.SIG_IGN)

(directory / "child-pid").write_text(str(os.getpid()))

with (directory / "heartbeat").open("a", buffering=1) as heartbeat:
    while True:
        heartbeat.write("alive\n")
        time.sleep(0.02)
