"""The Sphinx command helper cleans owned processes on actual interruption."""

import json
from pathlib import Path
import signal
import sys
import tempfile
import unittest

from .interrupt_support import RESULT_FILE, run_observer


@unittest.skipUnless(sys.platform == "linux", "Requires Linux child-subreaper support")
class TestInterruptedCommand(unittest.TestCase):
    def test_keyboard_interrupt_reaps_descendant_before_independent_fallback(self):
        with tempfile.TemporaryDirectory() as temporary:
            directory = Path(temporary)
            completed = run_observer(directory)
            self.assertEqual(
                completed.returncode, 0, completed.stdout + completed.stderr
            )
            observation = json.loads((directory / RESULT_FILE).read_text())

        diagnostic = json.dumps(observation, indent=2, sort_keys=True)

        self.assertTrue(observation["fallback_complete"], diagnostic)
        self.assertTrue(observation["original_interrupt_preserved"], diagnostic)
        self.assertEqual(observation["interrupt_type"], "KeyboardInterrupt", diagnostic)
        self.assertTrue(observation["owned_group_verified"], diagnostic)
        self.assertTrue(observation["unrelated_alive"], diagnostic)

        self.assertTrue(observation["leader_reaped_before_fallback"], diagnostic)
        self.assertTrue(observation["child_reaped_before_fallback"], diagnostic)
        self.assertEqual(observation["child_exit_signal"], signal.SIGKILL, diagnostic)
