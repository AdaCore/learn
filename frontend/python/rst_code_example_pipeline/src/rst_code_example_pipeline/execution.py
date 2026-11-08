
"""Serialize checks that use the same resolved metadata directory.

[check_record()](execution.py) supplies the local file lock used by
[check_code_block.check_block()](check_code_block.py). The checking function
holds it while loading previous results, running tools, cleaning generated
files, and publishing the outcome. Checks of different occurrence directories
can proceed independently. This lock is separate from the catalog's writer lock
and database transactions; it neither coordinates extraction nor restores files
or terminates external tools after a checking process dies.
"""

from __future__ import annotations

from collections.abc import Iterator
from contextlib import contextmanager
import fcntl
import os
from pathlib import Path
import stat


@contextmanager
def check_record(json_file: str) -> Iterator[None]:
    """Hold the exclusive checking lock for a metadata file's resolved directory.

    Use this [context
    manager](https://docs.python.org/3/library/contextlib.html#contextlib.contextmanager)
    in a with statement around the whole checking operation. json_file is a
    metadata path, resolved from the caller's cwd and through symbolic links.
    Its existing parent directory identifies the occurrence to lock. This
    function creates .rst_pipeline/check.lock below that directory and yields
    None after obtaining an exclusive
    [fcntl.flock](https://docs.python.org/3/library/fcntl.html#fcntl.flock). It
    waits without an overall deadline.

    The state directory and lock file must not be symlinks; the lock must be a
    regular file. Invalid locations raise ValueError or file-operation errors.
    The context closes its lock and directory descriptors on exit, releasing
    the lock, but retains the lock file between calls so later processes use
    the same file. Do not unlink it while checking processes might use it.

    The function runs no checking tools and opens no catalog. Path resolution,
    creation, opening, locking, and close errors propagate. Abrupt process
    death can release this lock while external tools remain alive; a retry is
    not guaranteed to be safe, and previously changed output is not rolled
    back.
    """
    directory = Path(json_file).resolve().parent / ".rst_pipeline"
    if directory.is_symlink():
        raise ValueError("Checking state must not be a symlink: " + str(directory))
    directory.mkdir(exist_ok=True)
    directory_fd = os.open(directory, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW)
    descriptor: int | None = None
    try:
        descriptor = os.open("check.lock", os.O_RDWR | os.O_CREAT | os.O_NOFOLLOW,
                             0o600, dir_fd=directory_fd)
        if not stat.S_ISREG(os.fstat(descriptor).st_mode):
            raise ValueError("Checking lock must be a regular file: " + str(directory))
        fcntl.flock(descriptor, fcntl.LOCK_EX)
        yield
    finally:
        if descriptor is not None:
            os.close(descriptor)
        os.close(directory_fd)
