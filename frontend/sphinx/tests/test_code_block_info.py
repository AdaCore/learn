"""Rendered metadata and diagnostics belong to the displayed occurrence."""

import copy
import hashlib
import json
import os
from pathlib import Path
import sys
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import patch

from docutils import nodes
from docutils.core import publish_doctree
from docutils.parsers.rst import directives

from code_block_info import CodeBlockInfo
from rst_code_example_pipeline import blocks, constants, inventory, identities
from rst_code_example_pipeline.chop import manual_chop
from widget_extension import WidgetCodeDirective

from .pipeline_support import (
    copy_fixture,
    file_snapshot,
    run_command,
    run_wrapper,
    sphinx_environment,
)

PROJECT = "Example"
FIRST_OUTPUT = "first occurrence output"
SECOND_OUTPUT = "second occurrence output"
RUN_LOG = "run.log"
MISSING_METADATA = {"_metadata": None}


class PipelineWorkspace(unittest.TestCase):
    def setUp(self):
        scratch = tempfile.TemporaryDirectory()
        self.addCleanup(scratch.cleanup)
        self.root = Path(scratch.name)
        self.source = self.root / "lesson.rst"
        self.build = self.root / "build"

    def read_block(self, path) -> blocks.CodeBlock:
        block = blocks.CodeBlock.from_json_file(str(path))
        assert block is not None, f"fixture metadata could not be loaded: {path}"
        return block


# ---------------------------------------------------------------------------
# Reading metadata for the displayed code block
# ---------------------------------------------------------------------------

class TestCodeBlockInfo(PipelineWorkspace):
    def setUp(self):
        super().setUp()
        environment = patch.dict(os.environ, {"SRC_TEST_DIR": str(self.root)})
        environment.start()
        self.addCleanup(environment.stop)

        self.block = blocks.CodeBlock(
            rst_file=str(self.source),
            line_start=4,
            line_end=10,
            text="!main.c\nint main(void) { return 0; }\n",
            language="c",
            project=PROJECT,
            main_file="main.c",
            gnat_version=[],
            gnatprove_version=[],
            gprbuild_version=[],
            compiler_switches=[],
            classes=[],
            manual_chop=True,
            buttons=["no"],
            accumulated_text_hash="a" * 128,
            accumulated_text_hash_short="a" * 32,
        )

    def write_record(self, block, suffix="", output=None):
        directory = (
            self.root / "projects" / block.project / (block.accumulated_text_hash_short + suffix)
        )
        directory.mkdir(parents=True, exist_ok=True)
        sources = manual_chop(block.text.splitlines())
        block.source_files = [source.basename for source in sources]
        for source in sources:
            (directory / source.basename).write_text(source.content)
        block.accumulated_text_hash = hashlib.sha512(
            identities.example_bytes(directory, block, block.source_files)
        ).hexdigest()
        block.to_json_file(str(directory / constants.BLOCK_INFO_FILENAME))

        if output is not None:
            (directory / RUN_LOG).write_text(output)

        return directory

    def lookup(self, line=5, filename=None):
        return CodeBlockInfo(
            PROJECT,
            str(filename or self.source),
            line,
            None,
        ).get_info()

    def test_each_occurrence_uses_its_own_logs_without_modifying_records(self):
        self.write_record(self.block, output=FIRST_OUTPUT)
        other = copy.deepcopy(self.block)
        other.line_start, other.line_end = 20, 25
        other.accumulated_text_hash_short = "b" * 32
        self.write_record(other, output=SECOND_OUTPUT)
        before = file_snapshot(self.root)

        first = self.lookup()
        second = self.lookup(line=21)

        self.assertEqual(first["run"], FIRST_OUTPUT)
        self.assertEqual(second["run"], SECOND_OUTPUT)
        self.assertEqual(second["_metadata"]["line_start"], 20)
        self.assertEqual(file_snapshot(self.root), before)

    def test_missing_occurrence_has_no_metadata(self):
        self.write_record(self.block)

        self.assertEqual(self.lookup(line=99), MISSING_METADATA)

    def test_same_basename_in_another_directory_is_not_the_source(self):
        self.write_record(self.block)
        different_source = self.root / "other" / self.source.name

        self.assertEqual(self.lookup(filename=different_source), MISSING_METADATA)

    def test_ambiguous_occurrence_has_no_metadata(self):
        self.write_record(self.block)
        other = copy.deepcopy(self.block)
        other.accumulated_text_hash_short = "b" * 32
        self.write_record(other)

        self.assertEqual(self.lookup(), MISSING_METADATA)

    def test_absent_environment_returns_no_information(self):
        self.write_record(self.block)

        with patch.dict(os.environ):
            os.environ.pop("SRC_TEST_DIR", None)
            self.assertEqual(self.lookup(), {})

    def test_corrupt_record_cannot_supply_logs(self):
        directory = self.write_record(self.block, output="unrelated output")
        (directory / constants.BLOCK_INFO_FILENAME).write_text("{")

        self.assertEqual(self.lookup(), MISSING_METADATA)


# ---------------------------------------------------------------------------
# Resolving source occurrences from directives
# ---------------------------------------------------------------------------

class TestDirectiveSourceOccurrence(PipelineWorkspace):
    def setUp(self):
        super().setUp()
        copy_fixture("repeated.rst", self.source)
        extracted = run_command(
            [
                "extract-code",
                "--build-dir",
                str(self.build),
                str(self.source),
            ]
        )
        self.assertEqual(extracted.returncode, 0, extracted.stdout + extracted.stderr)

        records = [
            (self.read_block(path), path)
            for path in self.build.rglob(constants.BLOCK_INFO_FILENAME)
        ]
        self.assertEqual(len(records), 4)
        records = [(block, path) for block, path in records if not block.no_check]
        self.assertEqual(len(records), 2)
        self.assertNotEqual(records[0][0].accumulated_text_hash_short, records[1][0].accumulated_text_hash_short)
        records.sort(key=lambda pair: pair[0].line_start)

        for (_, path), output in zip(records, (FIRST_OUTPUT, SECOND_OUTPUT)):
            (path.parent / RUN_LOG).write_text(output)

    def assert_outputs_in_source_order(self, text):
        for output in (FIRST_OUTPUT, SECOND_OUTPUT):
            self.assertEqual(text.count(output), 1, text)

        self.assertLess(text.index(FIRST_OUTPUT), text.index(SECOND_OUTPUT))

    def test_directive_offsets_select_both_occurrences(self):
        for builder in ("builder_html", "builder_epub"):
            with self.subTest(builder=builder):
                tags = SimpleNamespace(eval_condition=lambda name: name == builder)
                env = SimpleNamespace(app=SimpleNamespace(tags=tags))

                with patch.dict(
                    os.environ, {"SRC_TEST_DIR": str(self.build)}
                ), patch.dict(
                    getattr(directives, "_directives"), {"code": WidgetCodeDirective}
                ):
                    document = publish_doctree(
                        self.source.read_text(),
                        source_path=str(self.source),
                        settings_overrides={"env": env, "halt_level": 2},
                    )

                node_type = (
                    nodes.raw if builder == "builder_html" else nodes.literal_block
                )
                text = "\n".join(node.astext() for node in document.findall(node_type))
                self.assert_outputs_in_source_order(text)

    def test_real_html_and_epub_builds_preserve_occurrence_outputs(self):
        copy_fixture("conf.py", self.root / "conf.py")
        environment = sphinx_environment(self.build)

        for builder, page_name in (("html", "lesson.html"), ("epub", "lesson.xhtml")):
            with self.subTest(builder=builder):
                output = self.root / ("site-" + builder)
                rendered = run_command(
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
                    env=environment,
                )

                self.assertEqual(
                    rendered.returncode, 0, rendered.stdout + rendered.stderr
                )
                self.assert_outputs_in_source_order((output / page_name).read_text())


# ---------------------------------------------------------------------------
# Checking a selected occurrence through the wrapper
# ---------------------------------------------------------------------------

class TestSelectedWrapper(PipelineWorkspace):
    def test_extraction_failure_survives_successful_checking_and_can_be_repaired(self):
        copy_fixture("extraction-failure.rst", self.source)

        failed = run_wrapper(self.build, self.source)

        self.assertEqual(failed.returncode, 1, failed.stdout + failed.stderr)
        self.assertIn("Wrong language selected for prove button", failed.stdout)
        self.assertNotIn("Traceback", failed.stdout + failed.stderr)
        records = [
            (path, self.read_block(path))
            for path in self.build.rglob(constants.BLOCK_INFO_FILENAME)
        ]
        self.assertEqual(len(records), 2)
        self.assertFalse(any(block.prove_it for _, block in records))
        client_path, _ = next((path, block) for path, block in records if block.run_it)
        self.assertIn("later client ran", (client_path.parent / RUN_LOG).read_text())
        checked = json.loads(
            (client_path.parent / constants.BLOCK_CHECKS_FILENAME).read_text()
        )
        self.assertTrue(checked["checks"]["RUN"]["status_ok"])
        self.assertFalse(checked["checks"]["ACCUMULATION"]["status_ok"])
        self.assertFalse(checked["status_ok"])
        self.assertEqual(
            (client_path.parent / "values.h").read_text(), "#define VALUE 1"
        )

        copy_fixture("extraction-repaired.rst", self.source)

        repaired = run_wrapper(self.build, self.source)

        self.assertEqual(repaired.returncode, 0, repaired.stdout + repaired.stderr)
        current = list(self.build.rglob(constants.BLOCK_INFO_FILENAME))
        self.assertEqual(len(current), 2)
        clients = [path for path in current if self.read_block(path).run_it]
        self.assertEqual(len(clients), 1)
        checked = json.loads(
            (clients[0].parent / constants.BLOCK_CHECKS_FILENAME).read_text()
        )
        self.assertTrue(checked["status_ok"])


# ---------------------------------------------------------------------------
# Retaining the selected occurrence's source context
# ---------------------------------------------------------------------------

class TestSelectedContext(PipelineWorkspace):
    def setUp(self):
        super().setUp()
        copy_fixture("selected.rst", self.source)
        full = run_wrapper(self.build, self.source)
        self.assertEqual(full.returncode, 1, full.stdout + full.stderr)

        clients = []
        for path in self.build.rglob(constants.BLOCK_INFO_FILENAME):
            block = self.read_block(path)
            if block.run_it:
                clients.append((block, path))

        clients.sort(key=lambda pair: pair[0].line_start)
        self.assertEqual(len(clients), 2)
        self.first, self.selected = clients
        failed = json.loads(
            (self.first[1].parent / constants.BLOCK_CHECKS_FILENAME).read_text()
        )
        self.assertFalse(failed["status_ok"])
        self.persistent = inventory.Inventory(self.build)

    def check_selected_context(self):
        return run_wrapper(
            self.build,
            "--code-block-at",
            self.selected[0].line_start + 1,
            "--verbose",
            self.source,
        )

    def test_retained_unselected_failure_does_not_fail_selected_context(self):
        mutable_state = {self.persistent.path, self.persistent.catalog_path}
        retained = {
            path: content
            for path, content in file_snapshot(self.build).items()
            if path not in mutable_state
            and path.parent.name != "latest"
            and not path.name.startswith("extracted_projects_")
        }

        partial = self.check_selected_context()

        self.assertEqual(partial.returncode, 0, partial.stdout + partial.stderr)
        self.assertEqual(partial.stdout.count("already checked"), 1, partial.stdout)
        for path, content in retained.items():
            self.assertEqual(path.read_bytes(), content, str(path))

    def test_selected_extraction_changes_only_inventory_source_completeness(self):
        previous = json.loads(self.persistent.path.read_text())
        self.assertIs(previous["sources"][str(self.source)]["complete"], True)
        expected = copy.deepcopy(previous)
        expected["sources"][str(self.source)]["complete"] = False

        partial = self.check_selected_context()

        self.assertEqual(partial.returncode, 0, partial.stdout + partial.stderr)
        current = json.loads(self.persistent.path.read_text())
        self.assertIs(current["sources"][str(self.source)]["complete"], False)
        self.assertEqual(current, expected)

    def test_selected_check_advances_only_source_generation_and_completeness(self):
        catalog = self.persistent.catalog
        previous_sources, previous_generations = catalog.sources()
        previous_results = catalog.query_results()
        previous_records = catalog.records()
        expected_sources = copy.deepcopy(previous_sources)
        expected_sources[str(self.source)]["complete"] = False
        expected_generations = dict(previous_generations)
        expected_generations[str(self.source)] += 1

        partial = self.check_selected_context()

        self.assertEqual(partial.returncode, 0, partial.stdout + partial.stderr)
        self.assertEqual(catalog.sources(), (expected_sources, expected_generations))
        self.assertEqual(catalog.query_results(), previous_results)
        self.assertEqual(catalog.records(), previous_records)


if __name__ == "__main__":
    unittest.main()
