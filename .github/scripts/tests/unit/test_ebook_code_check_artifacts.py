"""Offline checks for e-book result selection, compatibility, and restoration.

Run from the repository root with
``python3 -m unittest discover -s .github/scripts/tests/unit``.
"""

from http.client import IncompleteRead
import contextlib
import importlib.util
import io
import json
import os
import shutil
from pathlib import Path
import stat
import sys
import tarfile
import tempfile
import unittest
from unittest import mock
from urllib.error import HTTPError
from urllib.parse import parse_qs, urlsplit


SPEC = importlib.util.spec_from_file_location(
    "ebook_code_check_artifacts",
    Path(__file__).resolve().parents[2] / "ebook_code_check_artifacts.py",
)
results = importlib.util.module_from_spec(SPEC)
PIPELINE_SRC = Path("frontend/python/rst_code_example_pipeline/src")
with mock.patch.object(sys, "path", [str(Path(__file__).resolve().parents[4] / PIPELINE_SRC), *sys.path]):
    SPEC.loader.exec_module(results)


def artifact(identifier, branch="topic", repository=11, created="2026-11-01",
             expired=False):
    return {
        "id": identifier,
        "expired": expired,
        "created_at": created,
        "workflow_run": {
            "id": identifier + 1000,
            "head_branch": branch,
            "head_repository_id": repository,
        },
    }


class ResultTests(unittest.TestCase):
    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory()
        self.addCleanup(self.temporary.cleanup)
        self.root = Path(self.temporary.name)
        self.env = {
            "GITHUB_API_URL": "https://api.example.invalid",
            "GH_TOKEN": "test-token",
            "GITHUB_REPOSITORY": "owner/learn",
            "GITHUB_REPOSITORY_ID": "11",
            "GITHUB_RUN_ID": "9999",
            "GITHUB_EVENT_NAME": "push",
            "GITHUB_REF": "refs/heads/topic",
            "GITHUB_BASE_REF": "",
            "GITHUB_HEAD_REF": "",
            "LEARN_PR_HEAD_REPOSITORY_ID": "",
            "LEARN_PR_HEAD_SHA": "",
            "GITHUB_OUTPUT": str(self.root / "outputs"),
        }
        self.environment = mock.patch.dict(os.environ, self.env)
        self.environment.start()
        self.addCleanup(self.environment.stop)

    def fake_api(self, pages, outcomes=None, comparisons=None):
        outcomes = outcomes or {}

        def request(path):
            if "/actions/artifacts?" in path:
                query = parse_qs(urlsplit(path).query)
                self.assertEqual(query["name"], ["compatible"])
                self.assertEqual(query["per_page"], ["100"])
                return {"artifacts": pages[int(query["page"][0]) - 1]}
            if "/compare/" in path:
                commits = urlsplit(path).path.rsplit("/", 1)[-1]
                self.assertIn(commits, comparisons or {})
                status = comparisons[commits]
                if isinstance(status, Exception):
                    raise status
                return {"status": status}
            run_id = int(path.rsplit("/", 1)[-1])
            run = {
                "status": "completed", "conclusion": "success",
                "path": results.WORKFLOW, "event": "push",
            }
            outcome = outcomes.get(run_id, {})
            if isinstance(outcome, HTTPError):
                raise outcome
            run.update(outcome)
            return run

        return mock.patch.object(results, "api", side_effect=request)

    def output(self):
        return dict(line.split("=", 1) for line in
                    (self.root / "outputs").read_text().splitlines())

    def select(self):
        with mock.patch.object(results, "artifact_name", return_value="compatible"), \
                contextlib.redirect_stdout(io.StringIO()):
            results.select(self.root)

    def api_responses(self, *payloads):
        return mock.patch.object(results, "urlopen", side_effect=[
            io.BytesIO(json.dumps(payload).encode()) for payload in payloads
        ])

    def test_own_branch_precedes_newer_main_and_other_branches(self):
        own = artifact(1, created="2026-11-01")
        with self.fake_api([[artifact(2, "main", created="2026-11-03"),
                             artifact(3, "other", created="2026-11-04"), own]]):
            self.assertEqual(results.find_artifact("compatible"), own)

    def test_newest_successful_own_branch_wins(self):
        newest = artifact(2, created="2026-11-03")
        with self.fake_api([[newest, artifact(1),
                             artifact(3, created="2026-11-04")]], {
            1003: {"status": "completed", "conclusion": "failure",
                   "path": results.WORKFLOW},
        }):
            self.assertEqual(results.find_artifact("compatible"), newest)

    def test_fork_branch_name_collision_does_not_count_as_own_branch(self):
        own = artifact(1, repository=22)
        self.stacked_pr()
        with self.fake_api([[artifact(2, repository=11, created="2026-11-03"), own]],
                           {1001: {"event": "pull_request"}}):
            self.assertEqual(results.find_artifact("compatible"), own)

    def test_only_repository_main_has_main_preference(self):
        main = artifact(1, "main", repository=11)
        with self.fake_api([[artifact(2, "main", repository=22,
                                      created="2026-11-03"), main]]):
            self.assertEqual(results.find_artifact("compatible"), main)

    def test_main_precedes_newer_other_branch(self):
        main = artifact(1, "main")
        with self.fake_api([[artifact(2, "other", created="2026-11-03"), main]]):
            self.assertEqual(results.find_artifact("compatible"), main)

    def test_unrelated_branches_and_forks_leave_a_push_without_saved_results(self):
        with self.fake_api([[artifact(1, "other"), artifact(2, "topic", repository=22),
                             artifact(3, "main", repository=22)]]) as api:
            self.select()
        self.assertEqual(self.output(), {"artifact_name": "compatible"})
        self.assertEqual(api.call_count, 1)

    def stacked_pr(self):
        os.environ.update(GITHUB_EVENT_NAME="pull_request", GITHUB_REF="refs/pull/17/merge",
                          GITHUB_SHA="test-merge", GITHUB_BASE_REF="parent",
                          GITHUB_HEAD_REF="topic", LEARN_PR_HEAD_SHA="pr-head",
                          LEARN_PR_HEAD_REPOSITORY_ID="22")

    def test_stacked_pr_prefers_its_own_run_to_a_newer_parent_push(self):
        self.stacked_pr()
        own = artifact(1, repository=22)
        with self.fake_api([[artifact(2, "parent", created="2026-11-04"), own]],
                           {1001: {"event": "pull_request"}}):
            self.assertEqual(results.find_artifact("compatible"), own)

    def test_parent_push_on_pr_history_precedes_main(self):
        self.stacked_pr()
        older_parent = artifact(1, "parent")
        newer_parent = artifact(2, "parent", created="2026-11-04")
        main = artifact(3, "main", created="2026-11-05")
        outcomes = {1001: {"head_sha": "older"}, 1002: {"head_sha": "newer"}}
        for older_status in ("ahead", "identical"):
            for newer_status in ("behind", "diverged"):
                with self.subTest(older=older_status, newer=newer_status), self.fake_api(
                    [[newer_parent, main, older_parent]], outcomes,
                    {"older...pr-head": older_status, "newer...pr-head": newer_status}
                ):
                    self.assertEqual(results.find_artifact("compatible"), older_parent)

    def test_unverifiable_parent_commit_falls_back_to_main(self):
        self.stacked_pr()
        main = artifact(2, "main")
        with self.fake_api([[artifact(1, "parent"), main]], {1001: {"head_sha": "gone"}},
                           {"gone...pr-head": IncompleteRead(b"short", 4)}):
            self.select()
        self.assertEqual(self.output()["artifact_id"], "2")

    def test_deleted_parent_run_falls_back_to_main(self):
        self.stacked_pr()
        main = artifact(2, "main")
        missing = HTTPError("https://api.github.com/", 404, "Run deleted", {}, None)
        with self.fake_api([[artifact(1, "parent"), main]], {1001: missing}):
            self.assertEqual(results.find_artifact("compatible"), main)

    def test_fallback_accepts_only_base_repository_pushes(self):
        self.stacked_pr()
        items = [artifact(1, "parent", repository=22), artifact(2, "main", repository=22),
                 artifact(3, "parent"), artifact(4, "main")]
        outcomes = {1003: {"event": "pull_request"}, 1004: {"event": "pull_request"}}
        with self.fake_api([items], outcomes):
            self.assertIsNone(results.find_artifact("compatible"))

    def test_tag_named_like_a_branch_uses_main(self):
        os.environ["GITHUB_REF"] = "refs/tags/topic"
        main = artifact(2, "main")
        with self.fake_api([[artifact(1), main]]):
            self.assertEqual(results.find_artifact("compatible"), main)

    def test_expired_current_failed_incomplete_and_other_workflow_are_skipped(self):
        items = [artifact(i, created=f"2026-11-{20-i:02d}") for i in range(1, 7)]
        items[0]["expired"] = True
        items[1]["workflow_run"]["id"] = 9999
        with self.fake_api([items], {
            1003: {"status": "completed", "conclusion": "failure",
                   "path": results.WORKFLOW},
            1004: {"status": "in_progress", "conclusion": None,
                   "path": results.WORKFLOW},
            1005: {"status": "completed", "conclusion": "success",
                   "path": ".github/workflows/other.yml"},
        }) as api:
            self.assertEqual(results.find_artifact("compatible"), items[5])
        self.assertEqual(api.call_count, 5)

    def test_second_page_is_considered_before_choosing(self):
        first = [artifact(i, "other", expired=True) for i in range(100)]
        second = artifact(101)
        with self.fake_api([first, [second]]) as api:
            self.assertEqual(results.find_artifact("compatible"), second)
        self.assertIn("page=2", api.call_args_list[1].args[0])

    def test_empty_artifact_list_falls_back_to_full_check(self):
        with self.fake_api([[]]):
            self.select()
        self.assertEqual(self.output(), {"artifact_name": "compatible"})

    def test_unusable_list_or_run_metadata_falls_back_to_full_check(self):
        for responses in ([None], [{"artifacts": None}], [{"artifacts": [None]}],
                          [{"artifacts": [artifact(1)]}, None]):
            with self.subTest(responses=responses), self.api_responses(*responses):
                self.select()
                self.assertEqual(self.output(), {"artifact_name": "compatible"})

    def test_malformed_entries_do_not_hide_an_eligible_artifact(self):
        entries = [None, dict(artifact(2), id=None), artifact(3, created=None),
                   dict(artifact(4), workflow_run="invalid"), artifact(5, branch=[]),
                   artifact(6)]
        with self.fake_api([entries]):
            self.select()
        self.assertEqual(self.output(), {"artifact_name": "compatible",
                                         "artifact_id": "6", "run_id": "1006"})

    def test_null_parent_comparison_still_allows_main(self):
        self.stacked_pr()
        page = {"artifacts": [artifact(1, "parent"), artifact(2, "main")]}
        push = {"event": "push", "status": "completed", "conclusion": "success",
                "path": results.WORKFLOW, "head_sha": "parent-sha"}
        with self.api_responses(page, push, None, push):
            self.select()
        self.assertEqual(self.output(), {"artifact_name": "compatible",
                                         "artifact_id": "2", "run_id": "1002"})

    def test_api_and_malformed_response_errors_fall_back_to_full_check(self):
        for error in (OSError("unavailable"), ValueError("invalid JSON"),
                      KeyError("artifacts"), IncompleteRead(b"short", 4)):
            with self.subTest(error=type(error).__name__):
                with mock.patch.object(results, "api", side_effect=error):
                    self.select()
                self.assertEqual(self.output(), {"artifact_name": "compatible"})

    def test_push_main_never_queries_or_restores_an_artifact(self):
        os.environ["GITHUB_REF"] = "refs/heads/main"
        with mock.patch.object(results, "find_artifact") as find:
            self.select()
        find.assert_not_called()
        self.assertEqual(self.output(), {"artifact_name": "compatible"})

    def test_pull_request_targeting_main_can_restore(self):
        self.stacked_pr()
        os.environ["GITHUB_BASE_REF"] = "main"
        for branch in ("topic", "main"):
            with self.subTest(source_branch=branch):
                os.environ["GITHUB_HEAD_REF"] = branch
                with self.fake_api([[artifact(1, branch=branch, repository=22)]],
                                   {1001: {"event": "pull_request"}}):
                    self.select()
                self.assertEqual(self.output(), {"artifact_name": "compatible",
                                                 "artifact_id": "1", "run_id": "1001"})


class CompatibilityTests(unittest.TestCase):
    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory()
        self.addCleanup(self.temporary.cleanup)
        self.root = Path(self.temporary.name)
        self.source = self.root / "content/course/page.rst"
        self.source.parent.mkdir(parents=True)
        self.source.write_text("initial example")

    def test_editing_adding_renaming_or_removing_a_chapter_keeps_key(self):
        initial = results.artifact_name(self.root)
        self.source.write_text("changed example")
        self.assertEqual(results.artifact_name(self.root), initial)
        added = self.source.with_name("new.rst")
        added.write_text("another example")
        self.assertEqual(results.artifact_name(self.root), initial)
        self.source.rename(self.source.with_name("renamed.rst"))
        self.assertEqual(results.artifact_name(self.root), initial)
        added.unlink()
        self.assertEqual(results.artifact_name(self.root), initial)

    def test_catalog_schema_changes_key(self):
        initial = results.artifact_name(self.root)
        with mock.patch.object(results, "SCHEMA", results.SCHEMA + 1):
            self.assertNotEqual(results.artifact_name(self.root), initial)

    def test_checkout_location_changes_key(self):
        initial = results.artifact_name(self.root)
        with tempfile.TemporaryDirectory() as temporary:
            relocated = Path(temporary) / "checkout"
            shutil.copytree(self.root, relocated)
            self.assertNotEqual(results.artifact_name(relocated), initial)

    def test_pipeline_source_edits_keep_key(self):
        module = self.root / PIPELINE_SRC / "rst_code_example_pipeline/catalog.py"
        module.parent.mkdir(parents=True)
        module.write_text("SCHEMA = 1")
        initial = results.artifact_name(self.root)
        module.write_text("# Updated documentation\nSCHEMA = 1")
        self.assertEqual(results.artifact_name(self.root), initial)

    def test_runner_image_revision_alone_keeps_key(self):
        initial = results.artifact_name(self.root)
        with mock.patch.dict(os.environ, {"ImageVersion": "another-revision"}):
            self.assertEqual(results.artifact_name(self.root), initial)

    def test_runner_and_python_environment_change_key(self):
        initial = results.artifact_name(self.root)
        for name in ("RUNNER_OS", "RUNNER_ARCH", "ImageOS"):
            with self.subTest(name=name), mock.patch.dict(os.environ, {name: "different"}):
                self.assertNotEqual(results.artifact_name(self.root), initial)
        with mock.patch.object(results.sys, "version", "different"):
            self.assertNotEqual(results.artifact_name(self.root), initial)
        with mock.patch.object(results.platform, "machine", return_value="different"):
            self.assertNotEqual(results.artifact_name(self.root), initial)
        with mock.patch.object(results.platform, "libc_ver", return_value=("other", "1")):
            self.assertNotEqual(results.artifact_name(self.root), initial)


class ArchiveTests(unittest.TestCase):
    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory()
        self.addCleanup(self.temporary.cleanup)
        self.root = Path(self.temporary.name)
        self.archive = self.root / "example-results.tar"
        self.destination = self.root / "restored" / "test_output"

    def write_archive(self, entries):
        with tarfile.open(self.archive, "w") as archive:
            for name, data, kind, target in entries:
                member = tarfile.TarInfo(name)
                member.type = kind
                member.linkname = target
                member.size = len(data)
                archive.addfile(member, io.BytesIO(data))

    def restore(self):
        with contextlib.redirect_stdout(io.StringIO()):
            results.restore(self.archive, self.destination)

    def test_pack_and_restore_preserve_hidden_state_logs_and_executable_mode(self):
        build = self.root / "frontend/dist/test_output"
        state = build / ".pipeline" / "state.json"
        state.parent.mkdir(parents=True)
        state.write_text(json.dumps({"checked": True}))
        log = build / "course" / "build.log"
        log.parent.mkdir()
        log.write_text("actual build evidence\n")
        executable = log.with_name("program")
        executable.write_bytes(b"program bytes")
        executable.chmod(0o755)
        with mock.patch.object(results, "__file__", str(self.root / ".github/scripts/ebook_code_check_artifacts.py")), \
                mock.patch.object(sys, "argv", ["ebook_code_check_artifacts.py", "pack", "--archive", str(self.archive)]):
            results.main()
        self.restore()
        self.assertEqual((self.destination / ".pipeline/state.json").read_bytes(), state.read_bytes())
        self.assertEqual((self.destination / "course/build.log").read_bytes(), log.read_bytes())
        restored = self.destination / "course/program"
        self.assertEqual(restored.read_bytes(), executable.read_bytes())
        self.assertEqual(stat.S_IMODE(restored.stat().st_mode), 0o755)

    def test_bad_archive_never_installs_partial_results(self):
        cases = [
            ("traversal", b"escaped", tarfile.REGTYPE, ""),
            ("/absolute/test_output/file", b"escaped", tarfile.REGTYPE, ""),
            ("test_output/../../escape", b"escaped", tarfile.REGTYPE, ""),
            ("test_output/link", b"", tarfile.SYMTYPE, "../../escape"),
            ("test_output/link", b"", tarfile.LNKTYPE, "../escape"),
        ]
        for entry in cases:
            with self.subTest(name=entry[0], kind=entry[2]):
                self.write_archive([
                    ("test_output/good", b"valid prefix", tarfile.REGTYPE, ""), entry,
                ])
                self.restore()
                self.assertFalse(self.destination.exists())
                self.assertFalse((self.root / "escape").exists())
                self.assertEqual(list(self.destination.parent.iterdir()), [])

    def test_truncated_archive_falls_back_without_partial_results(self):
        self.write_archive([("test_output/good", b"x" * 10000, tarfile.REGTYPE, "")])
        self.archive.write_bytes(self.archive.read_bytes()[:600])
        self.restore()
        self.assertFalse(self.destination.exists())
        self.assertEqual(list(self.destination.parent.iterdir()), [])

    def test_missing_or_unreadable_archive_falls_back_without_results(self):
        self.restore()
        self.assertFalse(self.destination.exists())
        self.archive.write_bytes(b"invalid tar data")
        self.restore()
        self.assertFalse(self.destination.exists())

    def test_archive_without_result_directory_is_not_installed(self):
        self.write_archive([])
        self.restore()
        self.assertFalse(self.destination.exists())

    def test_result_directory_cannot_be_a_symlink(self):
        self.write_archive([("test_output", b"", tarfile.SYMTYPE, ".")])
        self.restore()
        self.assertFalse(self.destination.exists())
        self.assertEqual(list(self.destination.parent.iterdir()), [])

    def test_existing_results_cannot_be_overwritten(self):
        self.destination.mkdir(parents=True)
        sentinel = self.destination / "existing"
        sentinel.write_text("preserved")
        with self.assertRaises(ValueError):
            self.restore()
        self.assertEqual(sentinel.read_text(), "preserved")


if __name__ == "__main__":
    unittest.main()
