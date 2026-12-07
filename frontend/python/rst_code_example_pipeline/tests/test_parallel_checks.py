"""Public checking interfaces preserve outcomes across isolated processes."""

import copy
import argparse
from dataclasses import FrozenInstanceError
import json
import os
from pathlib import Path
import shutil
import sys
import time
from contextlib import ExitStack
from types import SimpleNamespace
from typing import Any

import pytest

from rst_code_example_pipeline import (
    blocks,
    catalog,
    check_projects as cp,
    constants,
    inventory,
)
from rst_code_example_pipeline import extract_projects as ep
from rst_code_example_pipeline import check_code_block as cb, toolchain_info, workers
from .inventory_helpers import write_record as _write_record
from .inventory_helpers import extract_cli as _extract_cli
from .environment_helpers import tool_roots
from .parallel_helpers import (
    WORKERS,
    FIXTURES,
    BUILD_NAME,
    LESSON_NAME,
    SELECTION_NAME,
    PROJECTS,
    RETAINED_SELECTION,
    _program,
    _corpus,
    _file_state,
    _wait_state,
    _controlled_configuration,
    _start_check,
    _start_single,
    _finish,
    _check,
    _normalized_evidence,
    install_completed_pool,
    installed_configurations,
)
from .process_helpers import run_process
from .identity_helpers import section


# ---------------------------------------------------------------------------
# Preserving serial checking behavior
# ---------------------------------------------------------------------------

class TestInlineCheckingCompatibility:
    @pytest.mark.parametrize("jobs", [0, -1, True, 1.5, "2"])
    def test_invalid_api_jobs_cannot_reach_discovery(self, tmp_path, monkeypatch, jobs):
        monkeypatch.setattr(
            cp,
            "get_projects",
            lambda *args: pytest.fail("invalid jobs reached discovery"),
        )

        with pytest.raises(ValueError, match="positive integer"):
            cp.check_projects(str(tmp_path), jobs=jobs)

    @pytest.mark.parametrize("explicit", [False, True])
    def test_default_one_keeps_inline_callback_and_canonical_deduplication(
        self, tmp_path, monkeypatch, explicit
    ):
        source, root = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        source.write_text("Fixture source.\n")
        _, first, a = _write_record(root, source, project="Alpha")
        _, second, b = _write_record(root, source, project="Beta")
        alias = first.parent.with_name("alias")
        alias.symlink_to(first.parent, target_is_directory=True)

        monkeypatch.setattr(
            cp,
            "get_projects",
            lambda *args: {
                "Beta": [(b, str(second))],
                "Alpha": [(a, str(alias / first.name)), (a, str(first))],
            },
        )
        parent_pid, caller = os.getpid(), Path.cwd()
        seen = []

        def checked(block, metadata):
            seen.append((block.project, Path(metadata), os.getpid()))
            os.chdir(Path(metadata).parent)
            return block.project == "Beta"

        monkeypatch.setattr(cp, "check_block", checked)

        result = (
            cp.check_projects(str(root), jobs=1)
            if explicit
            else cp.check_projects(str(root))
        )

        assert result is True
        assert seen == [
            ("Alpha", first.resolve(), parent_pid),
            ("Beta", second.resolve(), parent_pid),
        ]
        assert Path.cwd() == caller

    def test_discovery_exception_restores_the_callers_directory(
        self, tmp_path, monkeypatch
    ):
        original = Path.cwd()

        def unreadable(*args):
            os.chdir(tmp_path)
            raise OSError("discovery interrupted")

        monkeypatch.setattr(cp, "get_projects", unreadable)

        with pytest.raises(OSError, match="discovery interrupted"):
            cp.check_projects(str(tmp_path), jobs=1)

        assert Path.cwd() == original


# ---------------------------------------------------------------------------
# Parallel job arguments in installed commands
# ---------------------------------------------------------------------------

class TestInstalledJobsArguments:
    @pytest.mark.parametrize("value,expected", [("1", 1), ("2", 2), ("+3", 3)])
    def test_public_jobs_type_integrates_with_argument_parser(self, value, expected):
        parser = argparse.ArgumentParser()
        parser.add_argument("--jobs", type=workers.positive_jobs)

        assert parser.parse_args(["--jobs", value]).jobs == expected

    @pytest.mark.parametrize("value", ["0", "-1", "fraction", ""])
    def test_public_jobs_type_reports_argument_error(self, value, capsys):
        parser = argparse.ArgumentParser()
        parser.add_argument("--jobs", type=workers.positive_jobs)

        with pytest.raises(SystemExit) as failure:
            parser.parse_args(["--jobs", value])

        assert failure.value.code == 2
        assert "--jobs: jobs must be a positive integer" in capsys.readouterr().err

    @pytest.mark.parametrize("option", ["--jobs", "-j"])
    @pytest.mark.parametrize("value", ["0", "-1", "not-a-number", None])
    def test_invalid_jobs_are_rejected_before_creating_build_state(
        self, tmp_path, option, value
    ):
        root = tmp_path / "not-created"
        command = ["check-code", "--build-dir", str(root), option]
        if value is not None:
            command.append(value)

        result = run_process(command, cwd=tmp_path)

        assert result.returncode == 2
        assert "error" in result.stderr.lower() and "jobs" in result.stderr
        assert not root.exists()


# ---------------------------------------------------------------------------
# Copying options and configuration to workers
# ---------------------------------------------------------------------------

class TestCopiedWorkerOptions:
    def test_default_options_use_ambient_configuration_and_restore_it(
        self, tool_roots, tmp_path, monkeypatch
    ):
        _, metadata, block = _write_record(
            tmp_path / BUILD_NAME, tmp_path / LESSON_NAME
        )
        before = copy.deepcopy(
            (
                toolchain_info.TOOLCHAIN_PATH,
                toolchain_info.DEFAULT_VERSION,
                toolchain_info.TOOLCHAINS,
            )
        )
        caller, calls = Path.cwd(), []

        def checked(*arguments, defer_inventory_for):
            assert defer_inventory_for is None
            assert (
                toolchain_info.TOOLCHAIN_PATH,
                toolchain_info.DEFAULT_VERSION,
                toolchain_info.TOOLCHAINS,
            ) == before
            calls.append(arguments)
            toolchain_info.DEFAULT_VERSION.clear()
            os.chdir(metadata.parent)
            print("default worker configuration")
            return False

        monkeypatch.setattr(cb, "check_block", checked)

        result = workers.check_record(block, str(metadata), workers.CheckOptions())

        assert calls == [(block, str(metadata), False, False, 0, False, True)]
        assert result == workers.CheckResult(
            False, False, "default worker configuration\n", ""
        )
        assert Path.cwd() == caller
        assert (
            toolchain_info.TOOLCHAIN_PATH,
            toolchain_info.DEFAULT_VERSION,
            toolchain_info.TOOLCHAINS,
        ) == before

    def test_capture_is_frozen_and_detached_from_later_parent_configuration(
        self, tool_roots
    ):
        previous = {
            "paths": copy.deepcopy(toolchain_info.TOOLCHAIN_PATH),
            "defaults": copy.deepcopy(toolchain_info.DEFAULT_VERSION),
            "versions": copy.deepcopy(toolchain_info.TOOLCHAINS),
        }
        options = workers.capture_options(True, True, 37, True, False)

        assert (
            options.verbose,
            options.all_diagnostics,
            options.max_columns,
            options.force_checks,
            options.reuse_previous,
        ) == (True, True, 37, True, False)
        assert json.loads(options.configuration) == previous
        toolchain_info.DEFAULT_VERSION["gnat"] = "later-default"
        toolchain_info.TOOLCHAINS["gnat"].append("later-installation")

        assert json.loads(options.configuration) == previous

        with pytest.raises(FrozenInstanceError):
            setattr(options, "max_columns", 999)

    @pytest.mark.parametrize(
        "outcome",
        ["pass", "failure", "os_error", "value_error", "system_exit", "interrupt"],
    )
    def test_worker_applies_options_and_restores_cwd_config_after_every_outcome(
        self, tool_roots, tmp_path, monkeypatch, capsys, outcome
    ):
        _, metadata, block = _write_record(
            tmp_path / BUILD_NAME, tmp_path / LESSON_NAME
        )
        options = workers.capture_options(True, True, 37, True, False)
        expected = json.loads(options.configuration)
        toolchain_info.DEFAULT_VERSION["gnat"] = "hostile-parent-default"
        before = copy.deepcopy(
            (
                toolchain_info.TOOLCHAIN_PATH,
                toolchain_info.DEFAULT_VERSION,
                toolchain_info.TOOLCHAINS,
            )
        )
        caller, calls = Path.cwd(), []

        def checked(*arguments, defer_inventory_for):
            assert defer_inventory_for is None
            calls.append(arguments)

            assert (
                toolchain_info.TOOLCHAIN_PATH,
                toolchain_info.DEFAULT_VERSION,
                toolchain_info.TOOLCHAINS,
            ) == (expected["paths"], expected["defaults"], expected["versions"])
            print("buffered standard output")
            print("buffered standard error", file=sys.stderr)
            os.chdir(metadata.parent)
            toolchain_info.DEFAULT_VERSION.clear()
            if outcome not in {"pass", "failure"}:
                raise {
                    "os_error": OSError("tool denied"),
                    "value_error": ValueError("bad storage"),
                    "system_exit": SystemExit(7),
                    "interrupt": KeyboardInterrupt("interrupted"),
                }[outcome]
            return outcome == "failure"

        monkeypatch.setattr(cb, "check_block", checked)

        result = workers.check_record(block, str(metadata), options)

        assert calls == [(block, str(metadata), True, True, 37, True, False)]
        assert result.has_error is (outcome != "pass")
        assert result.storage_error is (outcome not in {"pass", "failure"})
        assert "buffered standard output" in result.stdout
        assert result.stderr == "buffered standard error\n"
        if result.storage_error:
            assert "ERROR" in result.stdout and str(metadata) in result.stdout

        assert capsys.readouterr() == ("", "")
        assert Path.cwd() == caller
        assert (
            toolchain_info.TOOLCHAIN_PATH,
            toolchain_info.DEFAULT_VERSION,
            toolchain_info.TOOLCHAINS,
        ) == before

    @pytest.mark.parametrize("configuration", ["{", '{"paths":{}}'])
    def test_malformed_copied_configuration_is_visible_without_calling_checker(
        self, tmp_path, monkeypatch, configuration
    ):
        _, metadata, block = _write_record(
            tmp_path / BUILD_NAME, tmp_path / LESSON_NAME
        )
        before = copy.deepcopy(
            (
                toolchain_info.TOOLCHAIN_PATH,
                toolchain_info.DEFAULT_VERSION,
                toolchain_info.TOOLCHAINS,
            )
        )

        monkeypatch.setattr(
            cb,
            "check_block",
            lambda *args: pytest.fail("invalid configuration reached checker"),
        )

        result = workers.check_record(
            block, str(metadata), workers.CheckOptions(configuration=configuration)
        )

        assert (
            result.has_error is True
            and result.storage_error is True
            and "ERROR" in result.stdout
        )
        assert (
            toolchain_info.TOOLCHAIN_PATH,
            toolchain_info.DEFAULT_VERSION,
            toolchain_info.TOOLCHAINS,
        ) == before


# ---------------------------------------------------------------------------
# Collecting ordered output from successful and failed workers
# ---------------------------------------------------------------------------

class TestCompleteWorkerCollection:
    @pytest.mark.parametrize(
        "failure",
        ["ordinary", "storage", "exception", "base_exception", "submit", "result"],
    )
    def test_every_future_is_observed_in_order_and_storage_failure_prevents_selection_refresh(
        self, tmp_path, tool_roots, monkeypatch, capsys, failure
    ):
        root, source = tmp_path / BUILD_NAME, tmp_path / LESSON_NAME
        source.write_text("Fixture source.\n")
        records = [
            _write_record(root, source, project=name)
            for name in ("Alpha", "Beta", "Gamma")
        ]

        monkeypatch.setattr(
            cp,
            "get_projects",
            lambda *args: {
                block.project: [(block, str(path))]
                for _, path, block in reversed(records)
            },
        )

        monkeypatch.setattr(cp, "verbose", True)
        monkeypatch.setattr(cp, "all_diagnostics", True)
        monkeypatch.setattr(cp, "max_columns", 37)
        monkeypatch.setattr(cp, "force_checks", True)
        monkeypatch.setattr(cb, "LOOK_FOR_PREVIOUS_CHECKS", False)
        expected_configuration = {
            "paths": copy.deepcopy(toolchain_info.TOOLCHAIN_PATH),
            "defaults": copy.deepcopy(toolchain_info.DEFAULT_VERSION),
            "versions": copy.deepcopy(toolchain_info.TOOLCHAINS),
        }
        refreshed = []
        selection = root / SELECTION_NAME
        selection.write_text(RETAINED_SELECTION)
        selected = SimpleNamespace(
            sources={str(source): {}},
            records={str(source): [row[0] for row in records]},
            refresh_inventory=lambda *args: refreshed.append("refresh"),
            to_json_file=lambda *args: refreshed.append("publish"),
        )

        monkeypatch.setattr(ep.ProjectsList, "from_json_file", lambda *args: selected)

        seen, observed = install_completed_pool(
            monkeypatch, failure, expected_configuration
        )
        inventory_exports = []

        def refresh_inventory(store):
            assert observed[-1] == ("Gamma", "result")
            inventory_exports.append(store.root)

        monkeypatch.setattr(catalog.Catalog, "refresh_inventory_export", refresh_inventory)

        caller = Path.cwd()

        assert cp.check_projects(str(root), str(selection), jobs=2) is True
        assert Path.cwd() == caller
        assert seen == ["Alpha", "Beta", "Gamma"]
        assert inventory_exports == [root]
        output, errors = capsys.readouterr()

        assert output.index("start-Alpha\nend-Alpha") < output.index(
            "start-Gamma\nend-Gamma"
        )
        delivered = (
            PROJECTS if failure in {"ordinary", "storage"} else ("Alpha", "Gamma")
        )

        assert errors == "".join(f"stderr-{project}\n" for project in delivered)

        if failure in {"ordinary", "storage"}:
            assert (
                output.index("start-Alpha\nend-Alpha")
                < output.index("start-Beta\nend-Beta")
                < output.index("start-Gamma\nend-Gamma")
            )

        assert ("Gamma", "exception") in observed and ("Gamma", "result") in observed
        if failure == "ordinary":
            assert refreshed == ["refresh", "publish"]
        else:
            assert refreshed == [] and selection.read_text() == RETAINED_SELECTION
        if failure in {"exception", "base_exception"}:
            assert ("Beta", "result") not in observed


# ---------------------------------------------------------------------------
# Checking independent blocks in spawned processes
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestSpawnedChecking:
    def test_failed_inventory_refresh_preserves_the_selection_and_worker_result(
        self, tmp_path, monkeypatch, capsys
    ):
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        selection = build / SELECTION_NAME
        source.write_text(_program("Alpha"))
        _extract_cli(source, build, selection)
        original_selection = selection.read_bytes()
        state = inventory.Inventory(build)

        def deny_inventory_write(path, value):
            assert path == state.path
            raise PermissionError("inventory write denied")

        monkeypatch.setattr(catalog, "_atomic_json", deny_inventory_write)

        assert cp.check_projects(str(build), str(selection), jobs=2) is True
        output = capsys.readouterr().out
        assert f"{build}: Could not refresh inventory JSON" in output
        assert "inventory write denied" in output
        assert selection.read_bytes() == original_selection
        results = state.catalog.query_results()
        assert len(results) == 1 and results[0]["result"]["status_ok"] is True

    def test_queued_metadata_change_is_rejected_before_tools_and_later_blocks_complete(
        self, tmp_path, monkeypatch, capsys
    ):
        source, build = _corpus(tmp_path / "corpus")
        selection = build / SELECTION_NAME
        _extract_cli(source, build, selection)
        selected_bytes = selection.read_bytes()
        config, state, _ = _controlled_configuration(tmp_path)

        monkeypatch.setattr(toolchain_info, "TOOLCHAIN_PATH", config["paths"])

        monkeypatch.setattr(toolchain_info, "DEFAULT_VERSION", config["defaults"])

        monkeypatch.setattr(toolchain_info, "TOOLCHAINS", config["versions"])
        original = cp.get_projects

        def replace_after_discovery(*args, **kwargs):
            discovered = original(*args, **kwargs)
            _, filename = discovered["Beta"][0]
            current = blocks.CodeBlock.from_json_file(filename)

            assert current is not None
            current.classes.append("c-run-expect-failure")
            current.to_json_file(filename)
            store = inventory.Inventory(build)
            references = list(store.sources[str(source)]["records"])
            store.replace_source(
                str(source), inventory.digest(source.read_bytes()), references, True
            )
            return discovered

        monkeypatch.setattr(cp, "get_projects", replace_after_discovery)

        assert cp.check_projects(str(build), str(selection), jobs=2) is True
        assert "Queued block declarations changed" in capsys.readouterr().out
        assert selection.read_bytes() == selected_bytes
        entered = json.loads(state.read_text())["entries"]

        assert len(entered) == 2 and all(
            "/Beta/" not in item["cwd"] for item in entered
        )
        store = catalog.Catalog(build)
        outcomes = store.query_results()

        assert len(outcomes) == 2 and all(
            item["result"]["status_ok"] is True for item in outcomes
        )
        assert all("/Beta/" not in item["reference"] for item in outcomes)

    def test_abrupt_worker_death_reports_unreturned_work_without_invented_results(
        self, tmp_path
    ):
        source, build = _corpus(tmp_path / "corpus")
        selection = build / SELECTION_NAME
        _extract_cli(source, build, selection)
        before = selection.read_bytes()
        config, _, _ = _controlled_configuration(tmp_path, crash=True)

        stdout, stderr = _check(build, config, 2, selection=str(selection), expected=1)

        assert "BrokenProcessPool" in stdout + stderr
        assert selection.read_bytes() == before
        store = catalog.Catalog(build)

        assert len(store.records()) == 3
        assert all("/Beta/" not in row["reference"] for row in store.query_results())
        assert all(row["result"]["status_ok"] is True for row in store.query_results())
        # Retry after removing only the controlled process-kill condition.
        settings = Path(config["paths"]["root"]) / "gnat/fixture/bin/gcc.json"
        value = json.loads(settings.read_text())
        value["crash"] = False
        settings.write_text(json.dumps(value))

        _check(build, config, 2, expected=1)

        assert len(store.query_results()) == 3
        failed = next(
            row["result"]
            for row in store.query_results()
            if "/Beta/" in row["reference"]
        )

        assert (
            failed["status_ok"] is False
            and failed["checks"]["RUN"]["status_ok"] is False
        )

    def test_barrier_proves_bounded_overlap_isolated_cwd_config_and_ordered_diagnostics(
        self, tmp_path
    ):
        _, build = _corpus(tmp_path / "corpus")
        config, state, release = _controlled_configuration(tmp_path, wait=True)
        with _start_check(build, config, 2) as process:
            observed = _wait_state(
                state, lambda value: len(value["entries"]) >= 2, process
            )

            assert observed["active"] == 2 and observed["maximum"] == 2
            assert len({entry["worker"] for entry in observed["entries"]}) == 2
            assert len({entry["cwd"] for entry in observed["entries"]}) == 2
            release.touch()

            stdout, _ = _finish(process, expected=1)
        final = json.loads(state.read_text())

        assert final["active"] == 0 and final["maximum"] == 2
        assert len(final["entries"]) == len(final["exits"]) == 3
        assert (
            stdout.index("Checking project Alpha")
            < stdout.index("Checking project Beta")
            < stdout.index("Checking project Gamma")
        )
        store = catalog.Catalog(build)
        results = store.query_results()

        assert len(results) == 3
        for reference, row in store.records().items():
            project = row["record"]["block"]["project"]
            outcome = store.result(reference)

            assert outcome is not None and outcome["status_ok"] is (project != "Beta")
            assert (
                "outcome-" + project
                in (build / reference).with_name("run.log").read_text()
            )

    def test_sequential_parallel_warm_and_forced_results_preserve_actual_evidence(
        self, tmp_path
    ):
        _, sequential = _corpus(tmp_path / "sequential")
        _, parallel = _corpus(tmp_path / "parallel")
        config, state, _ = _controlled_configuration(tmp_path)

        _check(sequential, config, 1, expected=1)

        _check(parallel, config, 2, expected=1)
        first = catalog.Catalog(sequential)
        second = catalog.Catalog(parallel)
        first_results = {
            row["reference"]: _normalized_evidence(row["result"])
            for row in first.query_results()
        }
        second_results = {
            row["reference"]: _normalized_evidence(row["result"])
            for row in second.query_results()
        }

        assert first_results == second_results and len(first_results) == 3
        exported = json.loads((second.path.parent / "inventory.json").read_text())
        assert exported["sources"] == second.sources()[0]
        before = _file_state(parallel)
        calls = len(json.loads(state.read_text())["entries"])

        stdout, _ = _check(parallel, config, 2, expected=1)

        assert stdout.count("already checked") == 3
        assert _file_state(parallel) == before
        assert len(json.loads(state.read_text())["entries"]) == calls

        _check(parallel, config, 2, force=True, expected=1)

        assert len(json.loads(state.read_text())["entries"]) == calls + 3
        assert {
            row["reference"]: _normalized_evidence(row["result"])
            for row in second.query_results()
        } == second_results

    def test_parent_reuse_override_is_copied_into_spawned_workers(self, tmp_path):
        _, build = _corpus(tmp_path / "corpus", (("Alpha", 0), ("Beta", 0)))
        config, state, _ = _controlled_configuration(tmp_path)

        _check(build, config, 2, expected=0)
        count = len(json.loads(state.read_text())["entries"])

        assert count == 2

        _check(build, config, 2, reuse=False, expected=0)

        assert len(json.loads(state.read_text())["entries"]) == 4


# ---------------------------------------------------------------------------
# Serializing independent checks of the same occurrence
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestIndependentCheckerSerialization:
    def test_actual_alias_checker_waits_through_legacy_adoption_and_preserves_complete_evidence(
        self, tmp_path
    ):
        from .catalog_helpers import legacy_store

        _, build = _corpus(tmp_path / "corpus", (("Alpha", 0),))
        store = inventory.Inventory(build)
        reference = next(iter(store.catalog.records()))
        metadata = build / reference
        legacy_store(store)
        alias = metadata.parent.with_name("alias")
        alias.symlink_to(metadata.parent, target_is_directory=True)
        config, state, release = _controlled_configuration(tmp_path, wait=True)
        attempts = [tmp_path / "first-attempt", tmp_path / "second-attempt"]
        with ExitStack() as owned:
            first = owned.enter_context(_start_single(metadata, config, attempts[0]))
            _wait_state(state, lambda value: len(value["entries"]) == 1, first)
            lock = metadata.parent / ".rst_pipeline/check.lock"
            inode = lock.stat().st_ino

            assert not catalog.Catalog(build).exists
            inventory.Inventory(build).adopt_legacy()
            second = owned.enter_context(
                _start_single(alias / metadata.name, config, attempts[1])
            )
            deadline = time.monotonic() + 10
            while not attempts[1].exists() and time.monotonic() < deadline:
                assert second.poll() is None
                time.sleep(0.02)

            assert attempts[1].read_text() == "blocked-on-check-lock"
            assert json.loads(state.read_text())["maximum"] == 1
            assert len(json.loads(state.read_text())["entries"]) == 1
            release.touch()
            failed, _ = _finish(first, expected=1)

            assert "initialized during checking" in failed
            _finish(second, expected=0)

            assert lock.stat().st_ino == inode
            final = json.loads(state.read_text())

            assert final["maximum"] == 1 and len(final["entries"]) == 2

            result = catalog.Catalog(build).result(reference)

            assert result is not None and result["status_ok"] is True
            assert result["checks"]["BUILD"]["returncode"] == 0
            assert result["checks"]["RUN"]["status_ok"] is True
            assert "outcome-Alpha" in metadata.with_name("run.log").read_text()
            assert (
                json.loads(
                    metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_text()
                )
                == result
            )
            assert (
                json.loads(store.path.read_text())["sources"]
                == catalog.Catalog(build).sources()[0]
            )


# ---------------------------------------------------------------------------
# Checking with multiple installed toolchains
# ---------------------------------------------------------------------------

@pytest.mark.toolchain
class TestAvailableMixedToolchains:
    @pytest.mark.parametrize("gnat,builder,prover", installed_configurations())
    def test_configured_defaults_run_actual_selected_families_in_spawned_workers(
        self, tmp_path, gnat, builder, prover
    ):
        # The expected paths come from the selected row, independently of
        # production executable resolution. Missing defaults fail explicitly.
        toolchain_info.init_toolchain_info()
        config: dict[str, Any] = {
            "paths": dict(toolchain_info.TOOLCHAIN_PATH),
            "defaults": {"gnat": gnat, "gprbuild": builder, "gnatprove": prover},
            "versions": copy.deepcopy(toolchain_info.TOOLCHAINS),
        }
        expected = {}
        measured = {}
        for family, command in (
            ("gnat", "gcc"),
            ("gprbuild", "gprbuild"),
            ("gnatprove", "gnatprove"),
        ):
            path = (
                Path(config["paths"]["root"])
                / family
                / config["defaults"][family]
                / "bin"
                / command
            )

            assert path.is_file() and os.access(path, os.X_OK), str(path)
            expected[command] = str(path.resolve())
            probe = run_process([str(path), "--version"])
            assert probe.returncode == 0, probe.stdout + probe.stderr
            measured[command] = probe.stdout.partition("\n")[0]
        source, build = tmp_path / LESSON_NAME, tmp_path / BUILD_NAME
        ada = (FIXTURES / "main.adb").read_text()
        source.write_text(
            section(
                ada,
                language="ada",
                project="Ada",
                main="main.adb",
                button="run_button prove_button",
            )
            + _program("C")
        )
        _extract_cli(source, build)

        # Installed proof and build tools use a longer bounded wait.
        stdout, _ = _check(build, config, 2, expected=0, timeout=180)
        for command, path in expected.items():
            label = {"gcc": "GCC", "gprbuild": "GPRbuild", "gnatprove": "GNATprove"}[
                command
            ]

            assert label + ": " + path in stdout
        outcomes = catalog.Catalog(build).query_results()

        assert len(outcomes) == 2 and all(
            row["result"]["status_ok"] is True for row in outcomes
        )
        ada = next(row["result"] for row in outcomes if "/Ada/" in row["reference"])

        assert {"BUILD", "RUN", "PROVE"}.issubset(ada["checks"])
        assert all(
            ada["checks"][phase]["status_ok"] is True
            for phase in ("BUILD", "RUN", "PROVE")
        )
        assert ada["checks"]["SYNTAX"]["version"] == measured["gcc"]
        assert ada["checks"]["PROVE"]["version"] == measured["gnatprove"]
