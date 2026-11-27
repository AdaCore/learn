"""The maintained source archive recipe preserves sources and omits state."""

from pathlib import Path
import tempfile
import json
import unittest
import zipfile

from rst_code_example_pipeline import constants, extraction_cache, inventory

from .pipeline_support import copy_fixture, run_command

ARCHIVE_NAME = "ExampleArchive"
HEADER_NAME = "values.h"
HEADER_BYTES = b"#define VALUE 1"
NESTED_HEADER = Path("support") / "kept.h"
NESTED_BYTES = b"/* Legitimate nested source. */\n"
FRONTEND = Path(__file__).resolve().parents[2]


class TestSourceArchive(unittest.TestCase):
    def setUp(self):
        scratch = tempfile.TemporaryDirectory()
        self.addCleanup(scratch.cleanup)
        self.root = Path(scratch.name)
        self.source = self.root / "lesson.rst"
        self.build = self.root / "build"
        self.output = self.root / "output"
        copy_fixture("source.rst", self.source, group="archives")

    def test_actual_make_recipe_excludes_cache_and_preserves_sources(self):
        extracted = run_command(
            [
                "extract-code",
                "--build-dir",
                str(self.build),
                str(self.source),
            ]
        )

        self.assertEqual(extracted.returncode, 0, extracted.stdout + extracted.stderr)
        entries = list(
            extraction_cache.SourceCache(self.build).directory.glob("*.json")
        )
        self.assertEqual(len(entries), 1)
        persistent = inventory.Inventory(self.build)
        self.assertTrue(persistent.path.is_file())
        self.assertTrue(persistent.catalog_path.is_file())
        metadata = list(self.build.rglob(constants.BLOCK_INFO_FILENAME))
        self.assertEqual(len(metadata), 1)
        source_path = metadata[0].parent / HEADER_NAME
        self.assertEqual(source_path.read_bytes(), HEADER_BYTES)

        checked = run_command(
            ["check-code", "--build-dir", str(self.build), "--jobs", "2"]
        )

        self.assertEqual(checked.returncode, 0, checked.stdout + checked.stderr)
        private_lock = (
            metadata[0].parent / extraction_cache.STATE_DIRECTORY / "check.lock"
        )
        self.assertTrue(private_lock.is_file())
        retained_nested = metadata[0].parent / NESTED_HEADER
        retained_nested.parent.mkdir()
        retained_nested.write_bytes(NESTED_BYTES)

        archived = run_command(
            [
                "make",
                "-o",
                "test_content_courses",
                "test_content",
                "SRC_TEST_DIR=" + str(self.build),
                "BUILDDIR=" + str(self.output),
                "COMPLETE_SITE_BOOK=" + ARCHIVE_NAME,
            ],
            cwd=FRONTEND,
        )

        self.assertEqual(archived.returncode, 0, archived.stdout + archived.stderr)
        archive_path = self.output / "zip" / (ARCHIVE_NAME + "_code.zip")
        with zipfile.ZipFile(archive_path) as archive:
            names = archive.namelist()
            self.assertFalse(
                any(
                    extraction_cache.STATE_DIRECTORY in Path(name).parts
                    for name in names
                ),
                names,
            )
            self.assertEqual(
                archive.read(source_path.relative_to(self.build).as_posix()),
                HEADER_BYTES,
            )
            metadata_name = metadata[0].relative_to(self.build).as_posix()
            self.assertIn(metadata_name, names)
            saved = json.loads(archive.read(metadata_name))
            self.assertEqual(Path(metadata_name).parent.name, saved["accumulated_text_hash_short"])
            self.assertEqual(len(saved["accumulated_text_hash_short"]), 32)
            self.assertNotIn("occurrence_id", saved)
            self.assertNotIn("source_index", saved)
            self.assertEqual(
                archive.read(retained_nested.relative_to(self.build).as_posix()),
                NESTED_BYTES,
            )
