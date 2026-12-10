"""Saved references agree across ebook output and the maintained ZIP recipe."""

import json
from pathlib import Path
import zipfile

from rst_code_example_pipeline import constants

from .complete_example_support import CompleteExampleWorkspace
from .pipeline_support import run_command

FRONTEND = Path(__file__).resolve().parents[2]


class TestCompleteExampleReferences(CompleteExampleWorkspace):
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
                "published_rst_files=" + str(self.source),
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
