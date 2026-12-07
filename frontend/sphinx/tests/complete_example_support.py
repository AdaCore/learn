"""Build the repeated-example fixture and render it with Sphinx."""

import json
from pathlib import Path
import sys
import tempfile
import unittest

from rst_code_example_pipeline import constants

from .pipeline_support import copy_fixture, run_command, sphinx_environment


class CompleteExampleWorkspace(unittest.TestCase):
    def setUp(self):
        scratch = tempfile.TemporaryDirectory()
        self.addCleanup(scratch.cleanup)
        self.root = Path(scratch.name)
        self.build = self.root / "build"
        self.source = copy_fixture("repeated.rst", self.root / "lesson.rst")
        copy_fixture("conf.py", self.root / "conf.py")
        with (self.root / "conf.py").open("a") as config:
            config.write('\nlatex_engine = "xelatex"\n')
        extracted = run_command(
            ["extract-code", "--build-dir", str(self.build), str(self.source)]
        )
        self.assertEqual(extracted.returncode, 0, extracted.stdout + extracted.stderr)
        self.metadata = [
            json.loads(p.read_text())
            for p in self.build.rglob(constants.BLOCK_INFO_FILENAME)
        ]
        self.references = {m["accumulated_text_hash_short"] for m in self.metadata}
        self.assertEqual(len(self.references), 4)
        clients = [m for m in self.metadata if not m["no_check"]]
        self.assertEqual(len(clients), 2)
        self.assertEqual(clients[0]["text_hash"], clients[1]["text_hash"])
        self.assertEqual(clients[0]["text_hash_short"], clients[1]["text_hash_short"])
        self.assertNotEqual(clients[0]["accumulated_text_hash"], clients[1]["accumulated_text_hash"])

    def render(self, builder):
        output = self.root / ("site-" + builder)
        result = run_command(
            [
                sys.executable,
                "-m",
                "sphinx",
                "-q",
                "-b",
                builder,
                str(self.root),
                str(output),
            ],
            env=sphinx_environment(self.build),
        )
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        return output
