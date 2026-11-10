"""Hold the catalog lock until the parent explicitly releases it."""

import fcntl
import json
import sys

with open(sys.argv[1], "a+b") as stream:
    fcntl.flock(stream, fcntl.LOCK_EX)
    print(json.dumps({"event": "holding"}), flush=True)
    assert sys.stdin.readline().strip() == "release"
    fcntl.flock(stream, fcntl.LOCK_UN)
    print(json.dumps({"event": "released"}), flush=True)
