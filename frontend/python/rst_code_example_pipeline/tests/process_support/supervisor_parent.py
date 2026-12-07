"""Start one descendant and expose its private group before waiting for TERM."""

import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import time

directory = Path(sys.argv[1])
mode = sys.argv[2]
resistant = mode in ("resistant", "exited-leader")
child = subprocess.Popen(
    [
        sys.executable,
        str(Path(__file__).with_name("supervisor_descendant.py")),
        str(directory),
        "resistant" if resistant else "ordinary",
    ],
    stdout=subprocess.DEVNULL if resistant else None,
    stderr=subprocess.DEVNULL if resistant else None,
)


def reap_on_term(signum, frame):
    child.wait(timeout=5)
    (directory / "reaped").write_text(str(child.pid))

    if mode == "graceful":
        raise SystemExit(0)


if not resistant:
    signal.signal(signal.SIGTERM, reap_on_term)

deadline = time.monotonic() + 5
heartbeat = directory / "heartbeat"

while not heartbeat.exists() or heartbeat.read_text().count("\n") < 3:
    assert time.monotonic() < deadline, "descendant did not become ready"
    time.sleep(0.01)

print("parent standard output", flush=True)
print("parent standard error", file=sys.stderr, flush=True)
pending = directory / "ready.pending"
pending.write_text(json.dumps({"child": child.pid, "group": os.getpgrp()}))
pending.replace(directory / "ready.json")

if mode == "exited-leader":
    raise SystemExit(0)

while True:
    signal.pause()
