"""Check footnote definitions in the document Sphinx will render."""

from pathlib import Path
import tempfile
from types import SimpleNamespace
import unittest

from docutils import nodes
from docutils.utils import new_document
from sphinx.application import Sphinx
from sphinx.errors import SphinxError
from sphinx.util.docutils import docutils_namespace, patch_docutils

from footnote_checks import CheckFootnoteDefinitions


class TestFootnoteDefinitions(unittest.TestCase):
    def setUp(self):
        self.document = new_document("guide.rst")
        self.document.settings.env = SimpleNamespace(
            current_document=SimpleNamespace(docname="guide"),
            doc2path=lambda name: Path(name + ".rst"),
        )

    def test_reference_matches_any_id_on_its_definition(self):
        self.document += nodes.footnote(ids=["first", "second"])
        self.document += nodes.footnote_reference(refid="second", docname="guide")
        CheckFootnoteDefinitions(self.document).run()

    def test_same_id_in_another_document_cannot_satisfy_the_reference(self):
        self.document += nodes.footnote(ids=["note"], docname="appendix")
        paragraph = nodes.paragraph()
        paragraph.line = 12
        paragraph += nodes.footnote_reference(refid="note", docname="chapter")
        self.document += paragraph

        with self.assertRaises(SphinxError) as error:
            CheckFootnoteDefinitions(self.document).run()
        self.assertIn(
            f"chapter.rst:{paragraph.line}: footnote reference 'note' has no definition",
            str(error.exception),
        )

    def test_unresolved_reference_is_left_to_docutils(self):
        self.document += nodes.footnote_reference(refname="unresolved")
        CheckFootnoteDefinitions(self.document).run()


class TestConditionalFootnote(unittest.TestCase):
    def test_definition_is_checked_after_builder_filtering(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            source = root / "source"
            source.mkdir()
            (source / "conf.py").write_text(
                'project = "Footnotes"\nextensions = ["footnote_checks"]\n'
            )
            (source / "index.rst").write_text(
                "Footnotes\n=========\n\nSee the note [#detail]_.\n\n"
                ".. only:: html\n\n   .. [#detail] The HTML footnote definition.\n"
            )

            def build(builder):
                with patch_docutils(source), docutils_namespace():
                    app = Sphinx(
                        source, source, root / builder, root / (builder + "-doctrees"),
                        builder, status=None, warning=None,
                    )
                    app.build()

            build("html")
            page = (root / "html" / "index.html").read_text()
            self.assertIn("The HTML footnote definition.", page)

            with self.assertRaisesRegex(SphinxError, "has no definition in this document"):
                build("latex")
