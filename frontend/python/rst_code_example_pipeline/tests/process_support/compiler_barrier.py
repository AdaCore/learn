#!/usr/bin/env python3
"""Observe actual compiler overlap and optionally pause or kill its worker."""

import fcntl
import json
import os
from pathlib import Path
import sys
import time

BARRIER_TIMEOUT = 20


def update_state(destination, change):
    lock = destination.with_suffix(".lock")

    with lock.open("a+b") as stream:
        fcntl.flock(stream, fcntl.LOCK_EX)
        value = (
            json.loads(destination.read_text())
            if destination.exists()
            else {"active": 0, "maximum": 0, "entries": [], "exits": []}
        )
        change(value)
        temporary = destination.with_suffix(".new")
        temporary.write_text(json.dumps(value))
        temporary.replace(destination)


def observe_compilation(options, arguments):
    destination = Path(options["state"])
    entry = {
        "pid": os.getpid(),
        "worker": os.getppid(),
        "cwd": os.getcwd(),
        "args": arguments,
    }

    def enter(value):
        value["active"] += 1
        value["maximum"] = max(value["maximum"], value["active"])
        value["entries"].append(entry)

    def leave(value):
        value["active"] -= 1
        value["exits"].append(entry)

    update_state(destination, enter)

    try:
        if options["crash"] and Path.cwd().parent.name == options["failing_project"]:
            os.kill(os.getppid(), 9)
            raise SystemExit(86)

        deadline = time.monotonic() + BARRIER_TIMEOUT

        while options["wait"] and not Path(options["release"]).exists():
            if time.monotonic() > deadline:
                raise RuntimeError("test tool barrier timed out")

            time.sleep(0.02)
    finally:
        update_state(destination, leave)


def main():
    options = json.loads(Path(__file__).with_suffix(".json").read_text())
    arguments = sys.argv[1:]

    if "--version" not in arguments and "-c" in arguments:
        observe_compilation(options, arguments)

    os.execv(options["compiler"], [options["compiler"], *arguments])


if __name__ == "__main__":
    main()
