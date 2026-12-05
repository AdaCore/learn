"""Readable collision inputs and observations for static rendering tests."""

from dataclasses import dataclass
import hashlib
import json
import os
from pathlib import Path
import shutil
import sys

from rst_code_example_pipeline import blocks, catalog, constants, identities
from rst_code_example_pipeline.chop import manual_chop

from .pipeline_support import run_command

FRONTEND = Path(__file__).resolve().parents[2]
PACKAGE_TESTS = FRONTEND / "python" / "rst_code_example_pipeline" / "tests"
SHARED_FIXTURES = PACKAGE_TESTS / "fixtures" / "collisions"
STARTUP = PACKAGE_TESTS / "process_support" / "startup"
FIXTURES = Path(__file__).parent / "fixtures" / "collisions"
PUBLIC_HASHES = json.loads((SHARED_FIXTURES / "public-hashes.json").read_text())
SHORT_HASH = PUBLIC_HASHES["short"]
LONG_HASH = PUBLIC_HASHES["long"]
PROJECT = "Rendered"
MAIN_NAME = "main.c"
RUN_LOG = "run.log"
REUSE_NOTICE = "already checked"
LESSON_NAME = "lesson.rst"
FIRST_MARKER = "alpha"
SECOND_MARKER = "bravo"
FIRST_OUTPUT = FIRST_MARKER + "-panel"
SECOND_OUTPUT = SECOND_MARKER + "-panel"
MISSING_METADATA = {"_metadata": None}
BUILDERS = {"html": "lesson.html", "epub": "lesson.xhtml"}


def body(status=0):
    return (SHARED_FIXTURES / "body.c.in").read_text().replace("@STATUS@", str(status))


def sha(text):
    return hashlib.sha512(text.encode("utf-8")).hexdigest()


def text_hash(text):
    return hashlib.sha512(text.encode("utf-8")).hexdigest()


def block(source, text):
    return blocks.CodeBlock(
        rst_file=str(source),
        line_start=4,
        line_end=12,
        text=text,
        language="c",
        project=PROJECT,
        main_file=MAIN_NAME,
        gnat_version=[],
        gnatprove_version=[],
        gprbuild_version=[],
        compiler_switches=[],
        classes=["c-run"],
        manual_chop=True,
        buttons=["no"],
        accumulated_text_hash_short=SHORT_HASH,
        accumulated_text_hash=LONG_HASH,
        text_hash_short=SHORT_HASH,
        text_hash=LONG_HASH,
    )


def write_record(build, current, suffix=""):
    directory = build / "projects" / current.project / (current.accumulated_text_hash_short + suffix)
    directory.mkdir(parents=True, exist_ok=True)
    sources = manual_chop(current.text.splitlines())
    current.source_files = [source.basename for source in sources]
    for source in sources:
        (directory / source.basename).write_text(source.content)
    current.accumulated_text_hash = hashlib.sha512(
        identities.example_bytes(directory, current, current.source_files)
    ).hexdigest()
    current.to_json_file(str(directory / constants.BLOCK_INFO_FILENAME))
    return directory


def state(paths):
    return {path: (path.read_bytes(), path.stat().st_mtime_ns) for path in paths}


def lesson(marker, result):
    template = (FIXTURES / "lesson.rst.in").read_text()
    return template.replace("@MARKER@", marker).replace("@STATUS@", str(result))


@dataclass
class CheckedRendering:
    metadata: Path
    block: blocks.CodeBlock
    result: dict
    checked: object
    output: str
    source_text: str


class RenderingHistory:
    """Execute the stages once and retain independent observations of each."""

    def __init__(self, root):
        self.root = root
        self.docs = root / "docs"
        self.build = root / "build"
        self.docs.mkdir()
        shutil.copyfile(FIXTURES / "conf.py", self.docs / "conf.py")
        self.source = self.docs / LESSON_NAME
        self.selection = self.build / "selected.json"
        paths = [str(STARTUP), str(FRONTEND / "sphinx")]
        paths.extend(
            str(Path(entry).resolve())
            for entry in os.environ.get("PYTHONPATH", "").split(os.pathsep)
            if entry
        )
        self.environment = dict(
            os.environ,
            SRC_TEST_DIR=str(self.build),
            PYTHONPATH=os.pathsep.join(paths),
            PIPELINE_TEST_PUBLIC_HASHES=json.dumps(
                {"short": SHORT_HASH, "long": LONG_HASH}
            ),
        )

    def run(self, *arguments):
        return run_command(
            list(map(str, arguments)), cwd=self.root, env=self.environment
        )

    def extract_and_check(self, marker, expected_status):
        self.source.write_text(lesson(marker, expected_status))
        extracted = self.run(
            "extract-code",
            "--build-dir",
            self.build,
            "--extracted_projects",
            self.selection,
            self.source,
        )

        assert extracted.returncode == 0, extracted.stdout + extracted.stderr

        records = list((self.build / "projects").rglob(constants.BLOCK_INFO_FILENAME))

        assert len(records) == 1

        metadata = records[0]
        current = blocks.CodeBlock.from_json_file(str(metadata))

        assert current is not None

        checked = self.run(
            "check-code", "--extracted_projects", self.selection, "--verbose"
        )
        result = catalog.Catalog(self.build).result(
            metadata.relative_to(self.build).as_posix()
        )

        assert result is not None

        return CheckedRendering(
            metadata,
            current,
            result,
            checked,
            (metadata.parent / RUN_LOG).read_text(),
            self.source.read_text(),
        )

    def render(self, stage):
        pages = {}
        for builder, page in BUILDERS.items():
            output = self.root / f"{stage}-{builder}"
            doctrees = self.root / f"doctrees-{stage}-{builder}"
            rendered = self.run(
                sys.executable,
                "-m",
                "sphinx",
                "-q",
                "-E",
                "-a",
                "-b",
                builder,
                "-d",
                doctrees,
                self.docs,
                output,
            )

            assert rendered.returncode == 0, rendered.stdout + rendered.stderr

            pages[builder] = (output / page).read_text()

        return pages

    def evidence_paths(self, checked):
        return [
            checked.metadata,
            checked.metadata.parent / RUN_LOG,
            checked.metadata.parent / constants.BLOCK_CHECKS_FILENAME,
            catalog.Catalog(self.build).path,
        ]

    def execute(self):
        self.old = self.extract_and_check(FIRST_MARKER, 0)
        self.old_pages = self.render("old")
        self.retained_before = state(self.evidence_paths(self.old))
        self.source.write_text(lesson(SECOND_MARKER, 1))
        self.changed_source = self.source.read_text()
        self.before_extraction_pages = self.render("before-extraction")
        self.retained_after = state(self.retained_before)
        self.new = self.extract_and_check(SECOND_MARKER, 1)
        self.new_pages = self.render("new")
        self.warm_before = state(self.evidence_paths(self.new))
        self.warm = self.run(
            "check-code", "--extracted_projects", self.selection, "--verbose"
        )
        self.warm_after = state(self.warm_before)
        self.warm_result = catalog.Catalog(self.build).result(
            self.new.metadata.relative_to(self.build).as_posix()
        )
        self.warm_pages = self.render("warm")
        return self
