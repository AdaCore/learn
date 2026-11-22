"""Run one actual checker and report proven lock contention to its parent."""

import errno
import json
from pathlib import Path
import sys

from rst_code_example_pipeline import check_code_block, execution, toolchain_info


def main():
    metadata, raw_configuration, attempt_path = sys.argv[1:]
    configuration = json.loads(raw_configuration)
    attempt = Path(attempt_path)
    toolchain_info.TOOLCHAIN_PATH.clear()
    toolchain_info.TOOLCHAIN_PATH.update(configuration["paths"])
    toolchain_info.DEFAULT_VERSION.clear()
    toolchain_info.DEFAULT_VERSION.update(configuration["defaults"])
    toolchain_info.TOOLCHAINS.clear()
    toolchain_info.TOOLCHAINS.update(configuration["versions"])
    original = execution.fcntl.flock

    def observed(descriptor, operation):
        try:
            original(descriptor, operation | execution.fcntl.LOCK_NB)
        except OSError as error:
            if error.errno not in (errno.EACCES, errno.EAGAIN):
                raise

            attempt.write_text("blocked-on-check-lock")
            return original(descriptor, operation)

        attempt.write_text("acquired-check-lock")
        return None

    execution.fcntl.flock = observed
    check_code_block.verbose = True
    raise SystemExit(int(check_code_block.check_code_block_json(metadata)))


if __name__ == "__main__":
    main()
