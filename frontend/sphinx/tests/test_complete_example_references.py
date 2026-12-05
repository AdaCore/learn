"""Saved references agree across ebook output and the maintained ZIP recipe."""

import json
import os
from pathlib import Path
import sys
import tempfile
import unittest
import zipfile

from rst_code_example_pipeline import constants
from .pipeline_support import copy_fixture, run_command

FRONTEND = Path(__file__).resolve().parents[2]


class TestCompleteExampleReferences(unittest.TestCase):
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
            env=dict(os.environ, SRC_TEST_DIR=str(self.build)),
        )
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        return output

    def test_epub_and_latex_references_identify_exact_zip_directories(self):
        epub = self.render("epub")
        latex = self.render("latex")
        with zipfile.ZipFile(next(epub.glob("*.epub"))) as book:
            page = book.read("lesson.xhtml").decode("utf-8")
        tex = next(latex.glob("*.tex")).read_text()
        for reference in self.references:
            self.assertIn(reference, page)
            self.assertIn(reference, tex)
        for local in {m["text_hash_short"] for m in self.metadata} - self.references:
            self.assertNotIn(local, page)
            self.assertNotIn(local, tex)
        for internal_name in ("occurrence_id", "source_index", "project_sha256"):
            self.assertNotIn(internal_name, page)
            self.assertNotIn(internal_name, tex)

        result = run_command(
            [
                "make",
                "-o",
                "test_content_courses",
                "test_content",
                "SRC_TEST_DIR=" + str(self.build),
                "BUILDDIR=" + str(self.root / "archive"),
                "COMPLETE_SITE_BOOK=IdentityExample",
            ],
            cwd=FRONTEND,
        )
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        archive = self.root / "archive" / "zip" / "IdentityExample_code.zip"
        with zipfile.ZipFile(archive) as examples:
            self.assertFalse(
                any(
                    ".rst_pipeline" in Path(n).parts or "latest" in Path(n).parts
                    for n in examples.namelist()
                )
            )
            for metadata in self.metadata:
                reference = metadata["accumulated_text_hash_short"]
                prefix = "projects/Rendered/" + reference + "/"
                saved = json.loads(
                    examples.read(prefix + constants.BLOCK_INFO_FILENAME)
                )
                self.assertEqual(saved["accumulated_text_hash_short"], reference)
                for field in ("text_hash", "text_hash_short", "accumulated_text_hash"):
                    self.assertEqual(saved[field], metadata[field])
                self.assertNotIn("occurrence_id", saved)
                self.assertNotIn("source_index", saved)
                for name in metadata["effective_sources"]:
                    self.assertEqual(
                        examples.read(prefix + name),
                        (self.build / prefix / name).read_bytes(),
                    )
            clients = [m for m in self.metadata if not m["no_check"]]
            clients.sort(key=lambda m: m["line_start"])
            for metadata, message in zip(clients, [b"First", b"Second"]):
                prefix = "projects/Rendered/" + metadata["accumulated_text_hash_short"] + "/"
                self.assertIn(message, examples.read(prefix + "message.h"))

    def test_pdf_contains_the_saved_public_references(self):
        latex = self.render("latex")
        rendered = run_command(["make", "-C", str(latex), "all-pdf"], timeout=180)
        self.assertEqual(rendered.returncode, 0, rendered.stdout + rendered.stderr)
        pdf = next(latex.glob("*.pdf"))
        text = run_command(["pdftotext", "-layout", str(pdf), "-"])
        self.assertEqual(text.returncode, 0, text.stdout + text.stderr)
        for reference in self.references:
            self.assertIn(reference, text.stdout)
        for local in {m["text_hash_short"] for m in self.metadata} - self.references:
            self.assertNotIn(local, text.stdout)
        self.assertNotIn("occurrence_id", text.stdout)
        self.assertNotIn("source_index", text.stdout)
