from __future__ import annotations

import os
import re
import hashlib
import json
import time
from typing import Any

from . import constants

class CodeCheck(object):
    """Store one phase's outcome and the information needed to inspect it.

    The [check_code_block.check_block() function](check_code_block.py) creates these objects while
    it checks syntax, builds, runs, proves, or validates declarations.
    ``status_ok`` says whether that phase met the block's expectations;
    ``returncode`` stores the command's actual exit code when known. A build
    expected to fail can therefore have a nonzero exit code and a passing
    phase status. The enclosing [BlockCheck](checks.py) records the overall
    outcome.
    """

    version_report: str | None = None

    def __init__(self,
                 timestamp: float | None = None,
                 version: str | None = None,
                 status_ok: bool | None = None,
                 logfile: str | None = None,
                 cmdline: str | None = None,
                 returncode: int | None = None,
                 version_report: str | None = None) -> None:
        """Create a phase result from supplied fields, without validating reuse.

        Args:
            timestamp (float, optional): Phase time in seconds since the Unix
                epoch, as returned by
                [time.time()](https://docs.python.org/3/library/time.html#time.time).
                None uses the current time.
            version (str, optional): Version of the tool that ran this phase,
                or None when no version is recorded.
            version_report (str, optional): GNATprove's full version output,
                including any bundled prover versions it reports.
            status_ok (bool, optional): True if the phase met expectations,
                False if it failed, or None if its outcome is unknown.
            logfile (str, optional): Diagnostic-output path, or None when no
                log is recorded. The checking function saves relative paths
                that resolve from the block's extracted directory.
            cmdline (str, optional): Text describing the command that ran,
                or None when no command is recorded.
            returncode (int, optional): Actual command exit code, or None when
                unknown. Build records need a known integer code for reuse;
                zero means the compiler succeeded.
        """

        self.version: str | None = version
        if version_report is not None:
            self.version_report = version_report
        self.status_ok: bool | None = status_ok
        self.logfile: str | None = logfile
        self.cmdline: str | None = cmdline
        self.returncode: int | None = returncode
        self.timestamp: float = timestamp if timestamp is not None else time.time()


class BlockCheck(object):
    """Group a block's overall outcome with the records of its checking phases.

    The [check_code_block.check_block() function](check_code_block.py) creates these
    objects for checking. It uses [inventory.CheckSession](inventory.py) to load and
    save results through an existing catalog, or standalone result JSON when no catalog
    exists. The catalog also exports JSON beside the extracted files. The standalone
    [from_json_file()](checks.py) loader restores phase records as
    [CodeCheck](checks.py) objects. That method describes how constructor defaults
    handle missing or None timestamps. Construction alone does not establish that the
    result can be reused: [cache.can_reuse()](cache.py) also compares input identity and
    checks the phase records. Older results without a fingerprint remain loadable.

    For a source-checkout overview, see [saved
    results](../../ARCHITECTURE.md#saved-results).
    """

    # Old standalone exports omit this field. Keep that representation when
    # loading and serializing them, until a fresh check records its events.
    diagnostics: list[dict] | None = None

    @staticmethod
    def from_json_file(json_filename: str | None = None) -> BlockCheck | None:
        """Load a saved result and restore its phase records as CodeCheck objects.

        Args:
            json_filename (str, optional): Result path. None selects
                ``block_checks.json`` in the current working directory.

        Returns:
            BlockCheck, optional: The restored result, or None if the path is absent or
            is not a regular file. Supplied non-None timestamps and other phase fields
            are retained. A missing or None timestamp uses the constructor's
            current-time default; this is not evidence of an actual check. Older records
            may lack a fingerprint or completed-phase list and therefore be ineligible
            for reuse.

        Raises:
            OSError: If a regular result file cannot be read.
            ValueError: If its text cannot be decoded or parsed as JSON.
            TypeError: If record or phase fields cannot be passed to the
                corresponding constructor.
            AttributeError: If the saved phase collection is not a mapping.

        Note:
            This standalone loader propagates errors and does not validate reuse.
            Pipeline checking instead uses
            [inventory.CheckSession.load()](inventory.py), which requires actual saved
            overall and phase times before construction. That method reads authoritative
            catalog results when a catalog exists; catalog errors propagate without a
            JSON fallback. The checking function can attempt fresh checks after other
            handled errors while loading a standalone result.
            [cache.can_reuse()](cache.py) separately checks inputs, phase records, and
            logs.
        """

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
                 completed_checks: list[str] | None = None,
                 accumulated_text_hash: str | None = None,
                 accumulated_text_hash_short: str | None = None,
                 diagnostics: list[dict] | None = None) -> None:
        """Create an overall result and restore any supplied phase dictionaries.

        Args:
            text_hash (str): Hash of the block's own text, copied from
                [CodeBlock.text_hash](blocks.py).
            text_hash_short (str): The same block's shorter text hash, copied
                from `CodeBlock.text_hash_short`.
            accumulated_text_hash (str, optional): Hash used to verify the
                complete example's files and settings, copied from CodeBlock.
                None means the result has no accumulated hash.
            accumulated_text_hash_short (str, optional): Complete-example
                reference copied from CodeBlock. It names the extracted
                directory within the project. Missing values remain None
                when loading older standalone results.
            timestamp (float, optional): Result time in seconds since the Unix
                epoch, as returned by
                [time.time()](https://docs.python.org/3/library/time.html#time.time).
                None uses the current time.
            status_ok (bool, optional): True if all requested checks passed,
                False if the block failed, or None if the outcome is unknown.
            checks (dict, optional): Phase names mapped to CodeCheck objects
                or dictionaries containing their fields. None starts with
                no phase records.
            fingerprint (str, optional): Input digest computed by
                [cache.input_fingerprint()](cache.py), or None when unknown
                or absent from an older record.
            diagnostics (list, optional): Ordered checker messages and compiler
                locations. A fresh check records an empty list when it has none.
            completed_checks (list[str], optional): Saved sorted list of phase
                names, or None when absent. The reuse check compares it with
                ``checks`` to detect missing phase entries.
        """

        self.text_hash: str = text_hash
        self.text_hash_short: str = text_hash_short
        self.accumulated_text_hash: str | None = accumulated_text_hash
        self.accumulated_text_hash_short: str | None = accumulated_text_hash_short
        self.timestamp: float = timestamp if timestamp is not None else time.time()
        self.status_ok: bool | None = status_ok
        if diagnostics is not None:
            self.diagnostics = diagnostics
        self.fingerprint = fingerprint
        self.completed_checks = completed_checks
        self.checks: dict[str, CodeCheck] = {
            name: value if isinstance(value, CodeCheck) else CodeCheck(**value)
            for name, value in (checks or {}).items()
        }

    def to_json_file(self, json_filename: str | None = None) -> None:
        """Write the overall result and phase records to a JSON file.

        Args:
            json_filename (str, optional): Output path. None selects
                ``block_checks.json`` in the current working directory.

        Returns:
            None: The result is saved to the requested path.

        Note:
            Refreshes ``completed_checks`` from the keys in ``checks`` before
            opening the file. File and serialization errors propagate to the
            caller; this method does not restore an earlier file on failure.
        """
        self.completed_checks = sorted(self.checks)
        block_checks = self.__dict__

        if json_filename is None:
            json_filename = constants.BLOCK_CHECKS_FILENAME
        with open(json_filename, u'w') as f:
            json.dump(block_checks, f, indent=4, default=lambda __o: __o.__dict__)

    def add_check(self, check_type: str, code_check: CodeCheck) -> None:
        self.checks[check_type] = code_check
