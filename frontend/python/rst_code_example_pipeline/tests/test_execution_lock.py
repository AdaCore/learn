"""Independent checkers share one persistent lock for canonical metadata."""

import errno
import json
import os
from pathlib import Path

import pytest

from rst_code_example_pipeline import execution, inventory
from .catalog_process_helpers import (
    WORKERS,
    child as _child,
    event as _event,
    finished as _finished,
    release as _release,
)
from .inventory_helpers import BUILD_NAME, write_record as _write_record
from .identity_helpers import LESSON_NAME

LOCK_PATH = Path(".rst_pipeline") / "check.lock"


class TestPersistentRecordLock:
    @pytest.mark.parametrize("adopt_legacy", [False, True])
    @pytest.mark.parametrize("abrupt", [False, True])
    def test_alias_waiter_uses_same_inode_across_first_catalog_creation_and_holder_exit(
        self, tmp_path, adopt_legacy, abrupt
    ):
        root, source = tmp_path / BUILD_NAME, tmp_path / LESSON_NAME
        source.write_text("Legacy source input.\n")
        _, metadata, _ = _write_record(root, source)
        alias = metadata.parent.with_name("alias")
        alias.symlink_to(metadata.parent, target_is_directory=True)

        assert not inventory.Inventory(root).catalog.exists
        with _child(WORKERS / "hold_record.py", metadata) as holder:
            assert _event(holder) == {"event": "attempt"}
            _release(holder, "acquire")
            first = _event(holder)

            assert first["event"] == "entered"
            with _child(WORKERS / "hold_record.py", alias / metadata.name) as waiter:
                assert _event(waiter) == {"event": "attempt"}
                _release(waiter, "acquire")

                assert _event(waiter) == {"event": "blocked"}
                if adopt_legacy:
                    inventory.Inventory(root).adopt_legacy()

                    assert inventory.Inventory(root).catalog.exists
                lock = metadata.parent / LOCK_PATH

                assert lock.stat().st_ino == first["inode"]
                if abrupt:
                    holder.kill()

                    assert holder.wait(timeout=10) != 0
                else:
                    _release(holder, "release")

                    assert _event(holder) == {"event": "released"}
                    _finished(holder)
                entered = _event(waiter)

                assert entered == {"event": "entered", "inode": first["inode"]}
                _release(waiter, "release")

                assert _event(waiter) == {"event": "released"}
                _finished(waiter)

        assert lock.is_file() and lock.stat().st_ino == first["inode"]

        with execution.check_record(str(metadata)):
            assert lock.stat().st_ino == first["inode"]

    @pytest.mark.parametrize("raises", [False, True])
    def test_normal_return_and_exception_close_the_descriptor_but_retain_lock(
        self, tmp_path, monkeypatch, raises
    ):
        _, metadata, _ = _write_record(tmp_path / BUILD_NAME, tmp_path / LESSON_NAME)
        descriptors = []
        original = execution.fcntl.flock

        def capture(descriptor, operation):
            descriptors.append(descriptor)
            return original(descriptor, operation)

        monkeypatch.setattr(execution.fcntl, "flock", capture)
        try:
            with execution.check_record(str(metadata)):
                assert len(descriptors) == 1
                assert os.fstat(descriptors[0]).st_size == 0
                if raises:
                    raise RuntimeError("checking interrupted")
        except RuntimeError as error:
            assert raises and str(error) == "checking interrupted"

        with pytest.raises(OSError) as closed:
            os.fstat(descriptors[0])

        assert closed.value.errno == errno.EBADF
        assert (metadata.parent / LOCK_PATH).is_file()

    @pytest.mark.parametrize(
        "shape", ["state_symlink", "lock_symlink", "lock_directory", "lock_fifo"]
    )
    def test_unsafe_private_state_fails_without_touching_foreign_bytes(
        self, tmp_path, shape
    ):
        _, metadata, _ = _write_record(tmp_path / BUILD_NAME, tmp_path / LESSON_NAME)
        state = metadata.parent / ".rst_pipeline"
        foreign = tmp_path / "foreign"
        foreign.mkdir()
        sentinel = foreign / "check.lock"
        sentinel.write_bytes(b"unrelated evidence")
        if shape == "state_symlink":
            state.symlink_to(foreign, target_is_directory=True)
        else:
            state.mkdir()
            lock = state / "check.lock"
            if shape == "lock_symlink":
                lock.symlink_to(sentinel)
            elif shape == "lock_directory":
                lock.mkdir()
            else:
                os.mkfifo(lock)

        with pytest.raises((OSError, ValueError)):
            with execution.check_record(str(metadata)):
                pytest.fail("unsafe checking state acquired a lock")

        assert sentinel.read_bytes() == b"unrelated evidence"
