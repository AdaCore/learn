from __future__ import annotations

from collections.abc import Iterator
from contextlib import contextmanager
import fcntl
import os
from pathlib import Path
import stat


@contextmanager
def check_record(json_file: str) -> Iterator[None]:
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
