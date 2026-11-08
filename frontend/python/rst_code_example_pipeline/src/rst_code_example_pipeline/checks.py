from __future__ import annotations

import os
import re
import hashlib
import json
import time
from typing import Any

from . import constants

class CodeCheck(object):
    def __init__(self,
                 timestamp: float | None = None,
                 version: str | None = None,
                 status_ok: bool | None = None,
                 logfile: str | None = None,
                 cmdline: str | None = None,
                 returncode: int | None = None) -> None:

        self.version: str | None = version
        self.status_ok: bool | None = status_ok
        self.logfile: str | None = logfile
        self.cmdline: str | None = cmdline
        self.returncode: int | None = returncode
        self.timestamp: float = timestamp if timestamp is not None else time.time()


class BlockCheck(object):
    @staticmethod
    def from_json_file(json_filename: str | None = None) -> BlockCheck | None:

        if json_filename is None:
            json_filename = constants.BLOCK_CHECKS_FILENAME

        if os.path.isfile(json_filename):
            with open(json_filename, u'r') as f:
                block_checks_json = json.load(f)
                return BlockCheck(**block_checks_json)

        return None

    def __init__(self,
                 text_hash: str,
                 text_hash_short: str,
                 timestamp: float | None = None,
                 status_ok: bool | None = None,
                 checks: dict[str, CodeCheck | dict[str, Any]] | None = None,
                 fingerprint: str | None = None,
                 completed_checks: list[str] | None = None) -> None:

        self.text_hash: str = text_hash
        self.text_hash_short: str = text_hash_short
        self.timestamp: float = timestamp if timestamp is not None else time.time()
        self.status_ok: bool | None = status_ok
        self.fingerprint = fingerprint
        self.completed_checks = completed_checks
        self.checks: dict[str, CodeCheck] = {
            name: value if isinstance(value, CodeCheck) else CodeCheck(**value)
            for name, value in (checks or {}).items()
        }

    def to_json_file(self, json_filename: str | None = None) -> None:
        self.completed_checks = sorted(self.checks)
        block_checks = self.__dict__

        if json_filename is None:
            json_filename = constants.BLOCK_CHECKS_FILENAME
        with open(json_filename, u'w') as f:
            json.dump(block_checks, f, indent=4, default=lambda __o: __o.__dict__)

    def add_check(self, check_type: str, code_check: CodeCheck) -> None:
        self.checks[check_type] = code_check
