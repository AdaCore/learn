"""Hold one occurrence lock and report actual contention through JSON events."""

import errno
import json
from pathlib import Path
import sys

from rst_code_example_pipeline import execution


def emit(event, **details):
    print(json.dumps({"event": event, **details}), flush=True)


def main():
    metadata = Path(sys.argv[1])
    original = execution.fcntl.flock

    def observed(descriptor, operation):
        emit("attempt")
        assert sys.stdin.readline().strip() == "acquire"

        try:
            return original(descriptor, operation | execution.fcntl.LOCK_NB)
        except OSError as error:
            if error.errno not in (errno.EACCES, errno.EAGAIN):
                raise

            emit("blocked")
            return original(descriptor, operation)

    execution.fcntl.flock = observed

    with execution.check_record(str(metadata)):
        lock = metadata.resolve().parent / ".rst_pipeline" / "check.lock"
        emit("entered", inode=lock.stat().st_ino)
        assert sys.stdin.readline().strip() == "release"

    emit("released")


if __name__ == "__main__":
    main()
