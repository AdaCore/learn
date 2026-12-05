"""Expose actual extraction-lock contention, then run the real extractor."""

from contextlib import redirect_stdout
import errno
import io
import json
import hashlib
import os
from pathlib import Path
import sys
from types import SimpleNamespace

from rst_code_example_pipeline import execution, extract_projects

output = sys.stdout


def emit(event, **details):
    print(json.dumps({"event": event, **details}), file=output, flush=True)


def main():
    source, build = map(Path, sys.argv[1:3])
    os.chdir(build)
    if len(sys.argv) > 3:
        extract_projects.hashlib = SimpleNamespace(
            md5=lambda data: SimpleNamespace(hexdigest=lambda: "e" * 32),
            sha512=hashlib.sha512,
        )
    original = execution.fcntl.flock

    def observed(descriptor, operation):
        if not os.readlink("/proc/self/fd/" + str(descriptor)).endswith(
            "/extract.lock"
        ):
            return original(descriptor, operation)
        emit("attempt")
        assert sys.stdin.readline().strip() == "acquire"
        try:
            original(descriptor, operation | execution.fcntl.LOCK_NB)
        except OSError as error:
            if error.errno not in (errno.EACCES, errno.EAGAIN):
                raise
            emit("blocked")
            original(descriptor, operation)
        emit("entered")
        assert sys.stdin.readline().strip() == "extract"

    execution.fcntl.flock = observed
    diagnostics = io.StringIO()
    with redirect_stdout(diagnostics):
        failed = extract_projects.analyze_file(str(source))
    emit("done", failed=failed, diagnostics=diagnostics.getvalue())


if __name__ == "__main__":
    main()
