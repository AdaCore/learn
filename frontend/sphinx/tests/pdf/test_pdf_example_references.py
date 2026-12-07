"""Check the example references visible to readers of the compiled PDF."""

import re

from ..complete_example_support import CompleteExampleWorkspace
from ..pipeline_support import run_command


class TestPdfExampleReferences(CompleteExampleWorkspace):
    def test_each_pdf_listing_identifies_its_saved_example(self):
        latex = self.render("latex")
        rendered = run_command(["make", "-C", str(latex), "all-pdf"], timeout=180)
        self.assertEqual(rendered.returncode, 0, rendered.stdout + rendered.stderr)
        pdf = next(latex.glob("*.pdf"))
        text = run_command(["pdftotext", "-layout", str(pdf), "-"])
        self.assertEqual(text.returncode, 0, text.stdout + text.stderr)
        listings = re.split(r"(?m)^[ \t]*Listing \d+:[ \t]*", text.stdout)[1:]
        examples = sorted(self.metadata, key=lambda block: block["line_start"])
        self.assertEqual(len(listings), len(examples))
        for listing, block in zip(listings, examples):
            with self.subTest(line=block["line_start"]):
                filename, code = block["text"].strip().splitlines()
                self.assertEqual(listing.splitlines()[0].strip(), filename.removeprefix("!"))
                self.assertIn(code, listing)
                self.assertEqual(
                    re.findall(r"\bMD5:\s*([0-9a-f]{32})\b", listing),
                    [block["accumulated_text_hash_short"]],
                )
        for local in {m["text_hash_short"] for m in self.metadata} - self.references:
            self.assertNotIn(local, text.stdout)
        self.assertNotIn("occurrence_id", text.stdout)
        self.assertNotIn("source_index", text.stdout)
