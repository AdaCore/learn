"""Check saved example ownership after editing the course tree."""

from pathlib import Path
import sys
import tempfile
import unittest
from zipfile import ZipFile

from rst_code_example_pipeline.inventory import Inventory

from .pipeline_support import copy_fixture, run_command


FRONTEND = Path(__file__).resolve().parents[2]


class TestCourseOwnership(unittest.TestCase):
    def setUp(self):
        scratch = tempfile.TemporaryDirectory()
        self.addCleanup(scratch.cleanup)
        self.root = Path(scratch.name)
        self.content = self.root / "content"
        self.courses = self.content / "courses"
        self.chapters = self.courses / "intro-to-spark/chapters"
        self.chapters.mkdir(parents=True)
        self.chapter = copy_fixture("source.rst", self.chapters / "old.rst", group="archives")

    def make(self, output="retained", *options, success=True):
        result = run_command([
            "make", "-s", "test_all_content", f"CONTENT_DIR={self.content}",
            f"BUILDDIR={self.root / output}", "CODE_EXAMPLE_CHECK_JOBS=1", *options,
        ], cwd=FRONTEND)
        self.assertEqual(result.returncode == 0, success, result.stdout + result.stderr)
        return result.stdout + result.stderr

    def sources(self, output="retained"):
        return Inventory(self.root / output / "test_output").sources

    def archive(self, output="retained"):
        with ZipFile(self.root / output / "zip/learning-ada_code.zip") as archive:
            return {name: archive.read(name) for name in archive.namelist()}

    def test_chapter_rename_and_deletion_through_the_last_chapter(self):
        course = "example_courses=intro-to-spark"
        sibling = self.chapters / "stay.rst"
        sibling.write_text(self.chapter.read_text().replace("VALUE 1", "VALUE 2"))
        self.make("retained", course)
        saved = self.sources()[str(sibling)]["records"]
        renamed = self.chapter.rename(self.chapters / "new.rst")
        self.make("retained", course)
        self.make("clean", course)
        self.assertEqual(set(self.sources()), {str(renamed), str(sibling)})
        self.assertEqual(self.sources()[str(sibling)]["records"], saved)
        self.assertEqual(self.archive(), self.archive("clean"))

        old_reference, = self.sources()[str(renamed)]["records"]
        renamed.unlink()
        self.make("retained", course)
        self.assertEqual(set(self.sources()), {str(sibling)})
        self.assertFalse((self.root / "retained/test_output" / old_reference).parent.exists())
        sibling.unlink()
        self.make("retained", course)
        self.assertEqual(self.sources(), {})
        self.assertEqual(self.archive(), {})

    def test_renamed_course_after_manual_cleanup_or_a_complete_build(self):
        old = "intro-to-spark"
        new = "renamed-spark"
        manual_output = "frontend/dist"
        for output in (manual_output, "retained"):
            self.make(output, f"example_courses={old}")
        self.chapters.parent.rename(self.courses / new)
        # A course rename also updates the Make target and its registry entry.
        makefile = self.root / "Makefile"
        makefile.write_text((FRONTEND / "Makefile").read_text().replace(old, new))
        use_makefile = ["-f", str(makefile), "-o", str(makefile)]
        partial = [*use_makefile, f"example_courses={new}"]
        self.assertIn("Duplicate complete example", self.make(manual_output, *partial, success=False))
        record_owners = {name for name, entry in self.sources(manual_output).items() if entry["records"]}
        self.assertEqual(record_owners, {str(self.chapter)})
        cleanup = run_command([
            sys.executable, FRONTEND / "tests/retire_missing_chapters.py",
            "--chapter-dir", self.chapters,
        ], cwd=self.root)
        self.assertEqual(cleanup.returncode, 0, cleanup.stdout + cleanup.stderr)
        self.make(manual_output, *partial)

        for directory in (FRONTEND.parent / "content/courses").iterdir():
            if directory.is_dir() and directory.name != old:
                layout = "parts" if directory.name == "advanced-ada" else "chapters"
                (self.courses / directory.name / layout).mkdir(parents=True, exist_ok=True)
        self.make("retained", *use_makefile, "-j2")
        self.make("clean", *partial)
        for output in (manual_output, "retained", "clean"):
            self.assertEqual(set(self.sources(output)), {str(self.courses / new / "chapters/old.rst")})
            self.assertEqual(self.archive(output), self.archive("clean"))

    def test_invalid_chapter_directory_preserves_missing_course_records(self):
        self.make("retained", "example_courses=intro-to-spark")
        before = self.sources()
        reference, = before[str(self.chapter)]["records"]
        self.chapters.parent.rename(self.courses / "renamed-spark")
        invalid = self.courses / "other-course/chapters"
        invalid.parent.mkdir()
        invalid.touch()

        build = self.root / "retained/test_output"
        cleanup = run_command([
            sys.executable, FRONTEND / "tests/retire_missing_chapters.py",
            "--build-dir", build, "--all-courses", "--chapter-dir", invalid,
        ], cwd=self.root)
        self.assertNotEqual(cleanup.returncode, 0)
        self.assertIn(str(invalid), cleanup.stderr)
        self.assertEqual(self.sources(), before)
        self.assertTrue((build / reference).is_file())

    def test_hidden_and_partial_selections_keep_the_missing_owner(self):
        course = "example_courses=intro-to-spark"
        self.make("retained", course)
        self.chapter.unlink()
        hidden = self.content / "hidden_contents.txt"
        hidden.write_text("courses/intro-to-spark/chapters/*.rst\n")
        self.make("retained", course)
        self.assertIn(str(self.chapter), self.sources())
        self.make("retained", course, "HIDDEN_CONTENTS=", "TEST_OPTIONS=--code-block-at 1")
        self.assertIn(str(self.chapter), self.sources())
        self.make("retained", course, "HIDDEN_CONTENTS=")
        self.assertEqual(self.sources(), {})
