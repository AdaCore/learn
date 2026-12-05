"""Static output belongs to the displayed body when public hashes collide."""

import copy
import json
import os
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

from code_block_info import CodeBlockInfo
from rst_code_example_pipeline import blocks, constants, extraction_cache

from .collision_support import (
    SHORT_HASH,
    LONG_HASH,
    PROJECT,
    RUN_LOG,
    REUSE_NOTICE,
    LESSON_NAME,
    SECOND_MARKER,
    FIRST_OUTPUT,
    SECOND_OUTPUT,
    MISSING_METADATA,
    RenderingHistory,
    block,
    body,
    sha,
    text_hash,
    state,
    write_record,
)


class BodyLookupWorkspace(unittest.TestCase):
    def setUp(self):
        scratch = tempfile.TemporaryDirectory()
        self.addCleanup(scratch.cleanup)
        self.root = Path(scratch.name)
        self.source = self.root / LESSON_NAME
        environment = patch.dict(os.environ, {"SRC_TEST_DIR": str(self.root)})
        environment.start()
        self.addCleanup(environment.stop)


# ---------------------------------------------------------------------------
# Matching displayed bodies beyond their public hashes
# ---------------------------------------------------------------------------

class TestCodeBlockInfoBodyIdentity(BodyLookupWorkspace):
    def test_valid_forged_provenance_does_not_override_actual_text_or_legacy_calls(
        self,
    ):
        old, new = body(), body(status=1)
        current = block(self.source, old)
        inputs = extraction_cache.inputs(current)

        assert inputs is not None

        inputs["text_hash"] = text_hash(new)
        current.extraction = {
            "inputs": inputs,
            "key": sha(json.dumps(inputs, sort_keys=True)),
        }
        directory = write_record(self.root, current)
        saved_output = "saved successful output"
        (directory / RUN_LOG).write_text(saved_output)
        metadata = directory / constants.BLOCK_INFO_FILENAME
        loaded = blocks.CodeBlock.from_json_file(str(metadata))

        assert loaded is not None
        self.assertEqual(loaded.text, old)
        self.assertEqual(loaded.extraction, current.extraction)

        before = state([metadata, directory / RUN_LOG])
        args = (PROJECT, str(self.source), 5, SHORT_HASH)

        self.assertEqual(CodeBlockInfo(*args).get_info()["run"], saved_output)
        self.assertEqual(CodeBlockInfo(*args, None).get_info()["run"], saved_output)

        matching = CodeBlockInfo(*args, text_hash=text_hash(old)).get_info()

        self.assertEqual(matching["run"], saved_output)
        self.assertEqual(matching["_metadata"]["text"], old)
        self.assertEqual(CodeBlockInfo(*args, text_hash(new)).get_info(), MISSING_METADATA)
        self.assertEqual(state(before), before)

    def test_exact_body_disambiguates_complete_references_without_accepting_ambiguity(
        self,
    ):
        old = block(self.source, body())
        new = block(self.source, body(status=1))
        first = write_record(self.root, old)
        new.accumulated_text_hash_short = "b" * 32
        second = write_record(self.root, new)
        old_output, new_output = "old output", "new output"
        (first / RUN_LOG).write_text(old_output)
        (second / RUN_LOG).write_text(new_output)
        args = (PROJECT, str(self.source), 5, None)

        self.assertEqual(CodeBlockInfo(*args).get_info(), MISSING_METADATA)
        self.assertEqual(
            CodeBlockInfo(*args, text_hash(old.text)).get_info()["run"], old_output
        )
        self.assertEqual(
            CodeBlockInfo(*args, text_hash(new.text)).get_info()["run"], new_output
        )

        duplicate = copy.deepcopy(old)
        duplicate.accumulated_text_hash_short = "c" * 32
        write_record(self.root, duplicate)

        self.assertEqual(
            CodeBlockInfo(*args, text_hash(old.text)).get_info(), MISSING_METADATA
        )
        self.assertEqual(
            CodeBlockInfo(*args, text_hash(new.text)).get_info()["run"], new_output
        )


# ---------------------------------------------------------------------------
# Rendering colliding bodies in HTML and EPUB
# ---------------------------------------------------------------------------

class TestActualStaticCollisionRendering(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        scratch = tempfile.TemporaryDirectory()
        cls.addClassCleanup(scratch.cleanup)
        cls.history = RenderingHistory(Path(scratch.name)).execute()

    def assert_pages(self, pages, expected, forbidden):
        for builder, page in pages.items():
            with self.subTest(builder=builder):
                self.assertIn(expected, page)
                self.assertNotIn(forbidden, page)

    def assert_fresh_check(self, checked, expected_status, output):
        self.assertEqual(
            checked.checked.returncode,
            expected_status,
            checked.checked.stdout + checked.checked.stderr,
        )
        self.assertNotIn(REUSE_NOTICE, checked.checked.stdout)
        self.assertEqual(checked.block.text_hash, LONG_HASH)
        self.assertNotEqual(checked.block.accumulated_text_hash_short, SHORT_HASH)
        self.assertEqual(checked.metadata.parent.name, checked.block.accumulated_text_hash_short)
        self.assertIs(checked.result["status_ok"], expected_status == 0)
        self.assertIs(
            checked.result["checks"]["RUN"]["status_ok"], expected_status == 0
        )
        self.assertIn(output, checked.output)
        self.assertNotIn(output, checked.source_text)

    def test_unchanged_body_positive_control_renders_actual_successful_output(self):
        case = self.history

        self.assert_fresh_check(case.old, 0, FIRST_OUTPUT)
        self.assert_pages(case.old_pages, FIRST_OUTPUT, SECOND_OUTPUT)

    def test_edited_body_rejects_old_logs_before_extraction_without_modifying_evidence(
        self,
    ):
        case = self.history

        self.assertEqual(
            len(case.old.source_text.splitlines()),
            len(case.changed_source.splitlines()),
        )
        self.assertNotEqual(text_hash(case.old.block.text), text_hash(case.new.block.text))
        self.assert_pages(case.before_extraction_pages, SECOND_MARKER, FIRST_OUTPUT)
        self.assertEqual(case.retained_after, case.retained_before)

    def test_new_checked_body_renders_its_failed_runtime_output(self):
        case = self.history

        self.assert_fresh_check(case.new, 1, SECOND_OUTPUT)
        self.assertNotEqual(case.new.metadata, case.old.metadata)
        self.assertNotEqual(case.new.block.accumulated_text_hash_short, case.old.block.accumulated_text_hash_short)
        self.assertEqual(
            (case.new.block.line_start, case.new.block.line_end),
            (case.old.block.line_start, case.old.block.line_end),
        )
        self.assertNotEqual(
            case.new.result["fingerprint"], case.old.result["fingerprint"]
        )
        self.assertGreater(case.new.result["timestamp"], case.old.result["timestamp"])
        self.assert_pages(case.new_pages, SECOND_OUTPUT, FIRST_OUTPUT)

    def test_warm_failure_preserves_raw_evidence_and_rendered_output(self):
        case = self.history

        self.assertEqual(case.warm.returncode, 1, case.warm.stdout + case.warm.stderr)
        self.assertEqual(case.warm.stdout.count(REUSE_NOTICE), 1)
        self.assertEqual(case.warm_after, case.warm_before)
        self.assertEqual(case.warm_result, case.new.result)
        self.assert_pages(case.warm_pages, SECOND_OUTPUT, FIRST_OUTPUT)


if __name__ == "__main__":
    unittest.main()
