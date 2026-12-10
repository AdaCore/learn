"""Private tool roots distinguish selected commands from ambient decoys."""

import copy
import os
from pathlib import Path
import shutil

import pytest

from rst_code_example_pipeline import (
    cache,
    catalog,
    checks,
    chop,
    extraction_cache,
    inventory,
)
from rst_code_example_pipeline import check_code_block as checker
from rst_code_example_pipeline import toolchain_info as info
from rst_code_example_pipeline import toolchain_setup as setup
from .environment_helpers import (
    COMMANDS,
    OLD,
    NEW,
    block as _block,
    links as _links,
    install_tool,
    tool_roots,
)
from .process_helpers import run_process
from .inventory_helpers import write_record, stored


def run_tool(arguments, environment):
    result = run_process(arguments, env=environment)

    assert result.returncode == 0, result.stdout + result.stderr
    return result.stdout


# ---------------------------------------------------------------------------
# Resolving selected toolchain environments
# ---------------------------------------------------------------------------

class TestSelectedEnvironments:
    @pytest.mark.parametrize("selected", [False, True])
    @pytest.mark.parametrize(
        "family,command",
        [
            (family, command)
            for family, commands in COMMANDS.items()
            for command in commands
        ],
    )
    def test_concrete_resolution_and_execution_agree_for_every_family_command(
        self, tool_roots, selected, family, command
    ):
        _, paths = tool_roots
        block = _block(selected=selected)
        expected = paths[(family, OLD if selected else NEW, command)]

        with setup.environment(block) as env:
            actual = setup.executable(command, env)

            assert actual is not None and Path(actual).resolve() == expected
            output = run_tool([actual, "--version"], env)

            assert (
                output.strip()
                == family + "/" + (OLD if selected else NEW) + "/" + command
            )

    @pytest.mark.parametrize("driver", ["gprbuild", "gnatprove"])
    def test_driver_path_uses_independently_selected_compiler_despite_bundled_decoys(
        self, tool_roots, driver
    ):
        _, paths = tool_roots
        block = _block()
        block.gnat_version = ["selected", OLD]
        block.gprbuild_version = ["selected", NEW]

        with setup.environment(block) as env:
            resolved = setup.executable(driver, env)

            assert (
                resolved is not None and Path(resolved) == paths[(driver, NEW, driver)]
            )
            output = run_tool([resolved, "--driver-compiler"], env)

            assert output.strip() == "gnat/" + OLD + "/gcc"
            via_path = shutil.which("gcc", path=env["PATH"])

            assert (
                via_path is not None
                and Path(via_path).resolve() == paths[("gnat", OLD, "gcc")]
            )

    @pytest.mark.parametrize("failure", [False, True])
    def test_independent_mappings_preserve_parent_environment_and_alias_inodes(
        self, tool_roots, failure
    ):
        root, _ = tool_roots
        before_environment, before_links = dict(os.environ), _links(root)
        try:
            with setup.environment(_block()) as first:
                assert first is not os.environ
                first["ONLY_THIS_CHILD"] = "private"

                with setup.environment(_block(selected=True)) as second:
                    assert "ONLY_THIS_CHILD" not in second
                    assert second is not first
                    assert (
                        os.environ == before_environment
                        and _links(root) == before_links
                    )
                if failure:
                    raise RuntimeError("caller failed")
        except RuntimeError as error:
            assert failure and str(error) == "caller failed"

        assert os.environ == before_environment and _links(root) == before_links

    @pytest.mark.parametrize("family", list(COMMANDS))
    @pytest.mark.parametrize("damage", ["version", "command"])
    def test_explicit_unavailable_selection_cannot_fall_through_to_ambient_default(
        self, tool_roots, family, damage
    ):
        root, paths = tool_roots
        block = _block(selected=True)
        if damage == "version":
            setattr(block, family + "_version", ["selected", "unavailable"])
        else:
            paths[(family, OLD, COMMANDS[family][0])].unlink()
        before = _links(root)

        with pytest.raises(
            (OSError, ValueError),
            match="(?i)(unavailable|missing|tool|executable|version)",
        ):
            with setup.environment(block, commands=COMMANDS[family]):
                pytest.fail("unavailable explicit tool selection was accepted")

        assert _links(root) == before

    @pytest.mark.parametrize("family", list(COMMANDS))
    def test_default_version_uses_current_configuration_instead_of_old_block_metadata(
        self, tool_roots, family
    ):
        block = _block()

        assert setup.version(block, family) == NEW
        info.DEFAULT_VERSION[family] = OLD

        assert setup.version(block, family) == OLD
        setattr(block, family + "_version", ["selected", NEW])

        assert setup.version(block, family) == NEW

    def test_unavailable_irrelevant_default_families_do_not_disable_manual_c(
        self, tool_roots
    ):
        root, _ = tool_roots
        for family in COMMANDS:
            info.DEFAULT_VERSION[family] = "not-installed"
        block = _block(language="c")

        with setup.environment(block, commands=()) as env:
            assert env["PATH"] and _links(root)
            identity = extraction_cache.inputs(block, env=env)

            assert identity is not None and identity["tool"] is None

    def test_missing_nonrequired_selected_command_cannot_be_found_by_a_driver_in_ambient_path(
        self, tool_roots
    ):
        _, paths = tool_roots
        block = _block()
        block.gnat_version = ["selected", OLD]
        paths[("gnat", OLD, "gcc")].unlink()
        # Only the top-level builder is requested. Its known compiler family is
        # still explicitly selected, so an ambient compiler must not leak in.

        with pytest.raises(
            (OSError, ValueError), match="(?i)(unavailable|missing|tool|executable)"
        ):
            with setup.environment(block, commands=("gprbuild",)) as env:
                driver = setup.executable("gprbuild", env)

                assert driver is not None
                actual = run_tool([driver, "--driver-compiler"], env).strip()
                pytest.fail("driver executed an unselected compiler: " + actual)

    @pytest.mark.parametrize("family", list(COMMANDS))
    @pytest.mark.parametrize("target_exists", [False, True])
    def test_legacy_reset_still_removes_present_and_dangling_selected_links(
        self, tool_roots, family, target_exists
    ):
        root, _ = tool_roots
        if not target_exists:
            link = root / "selected" / family
            link.unlink()
            link.symlink_to(root / family / "missing", target_is_directory=True)

            assert not link.exists() and link.is_symlink()
        defaults = {
            path: (os.readlink(path), path.lstat().st_ino)
            for path in (root / "default").iterdir()
        }
        setup.reset_toolchain()

        assert list((root / "selected").iterdir()) == []
        assert {
            path: (os.readlink(path), path.lstat().st_ino)
            for path in (root / "default").iterdir()
        } == defaults


# ---------------------------------------------------------------------------
# Matching tool identities to the commands actually used
# ---------------------------------------------------------------------------

class TestToolIdentityParity:
    @staticmethod
    def _install_proof_identity_fixture(tool_roots):
        root, paths = tool_roots
        for version in (OLD, NEW):
            prefix = root / "gnatprove" / version
            paths[("gnatprove", version, "gnatprove")].write_bytes(b"\x7fELFfixture")
            for name in ("gnat2why", "gnatwhy3", "why3", "spark_report"):
                install_tool(prefix / "libexec/spark/bin" / name, name)
            config = prefix / "share/spark/config/gnatprove.conf"
            config.parent.mkdir(parents=True)
            config.write_text("test configuration")

    def test_fresh_environment_lifetimes_do_not_change_checking_identity(
        self, tool_roots, tmp_path, monkeypatch
    ):
        self._install_proof_identity_fixture(tool_roots)
        block = _block()
        monkeypatch.chdir(tmp_path)
        (tmp_path / "main.adb").write_text(block.text)
        block.source_files = ["main.adb"]
        versions = {
            command: "stable measured " + command
            for commands in COMMANDS.values()
            for command in commands
        }
        fingerprints = []
        for _ in range(2):
            with setup.environment(block) as env:
                fingerprints.append(
                    cache.input_fingerprint(block, 80, versions, env=env)
                )

        assert fingerprints[0] is not None and fingerprints[0] == fingerprints[1]

    def test_selected_gnatchop_identity_matches_actual_concrete_command(
        self, tool_roots
    ):
        _, paths = tool_roots
        block = _block(selected=True)

        with setup.environment(block, commands=("gnatchop",)) as env:
            identity = extraction_cache._tool_identity(env=env)

            assert identity == {
                "path": str(paths[("gnat", OLD, "gnatchop")]),
                "version": "gnat/" + OLD + "/gnatchop",
            }
            inputs = extraction_cache.inputs(block, env=env)

            assert inputs is not None and inputs["tool"] == identity

    def test_concrete_tool_path_changes_identity_even_when_reported_version_is_equal(
        self, tool_roots, tmp_path, monkeypatch
    ):
        self._install_proof_identity_fixture(tool_roots)
        block = _block()
        monkeypatch.chdir(tmp_path)
        (tmp_path / "main.adb").write_text(block.text)
        block.source_files = ["main.adb"]
        versions = {
            command: "unchanged measured version"
            for commands in COMMANDS.values()
            for command in commands
        }

        with setup.environment(block) as first:
            before = cache.input_fingerprint(block, 80, versions, env=first)
        info.DEFAULT_VERSION["gnat"] = OLD

        with setup.environment(block) as second:
            after = cache.input_fingerprint(block, 80, versions, env=second)

        assert before is not None and after is not None and before != after

    def test_real_chopping_uses_supplied_environment_without_parent_path_mutation(
        self, tool_roots, monkeypatch
    ):
        _, paths = tool_roots
        path = paths[("gnat", OLD, "gnatchop")]
        install_tool(path, "selected-chopper", mode="chop")
        before = copy.deepcopy(dict(os.environ))

        with setup.environment(_block(selected=True), commands=("gnatchop",)) as env:
            resources = chop.real_gnatchop(["ignored fixture text"], env=env)

            assert [resource.basename for resource in resources] == [
                "one.ads",
                "main.adb",
            ]
            assert resources[0].content == "package One is end One;"

        assert dict(os.environ) == before


# ---------------------------------------------------------------------------
# Isolating toolchain environments during checking
# ---------------------------------------------------------------------------

class TestCheckingEnvironmentBoundary:
    @pytest.mark.parametrize("reuse", [None, False, True])
    def test_checking_uses_copied_environment_without_legacy_alias_mutation(
        self, tool_roots, tmp_path, monkeypatch, reuse
    ):
        root, _ = tool_roots
        _, metadata, block = write_record(tmp_path / "build", tmp_path / "lesson.rst")
        block.gnat_version = block.gnatprove_version = block.gprbuild_version = [
            "default",
            OLD,
        ]
        parent_environment, aliases, caller = dict(os.environ), _links(root), Path.cwd()
        seen = []

        def checked(
            actual, path, verbose, all_diagnostics, columns, force, env, previous,
            *, defer_inventory_for,
        ):
            assert defer_inventory_for is None
            seen.append(
                (actual, path, verbose, all_diagnostics, columns, force, previous)
            )
            compiler = setup.executable("gcc", env)

            assert compiler is not None and Path(compiler).is_file()
            assert env is not os.environ and os.environ == parent_environment
            os.chdir(metadata.parent)
            return False

        monkeypatch.setattr(checker, "_check_block", checked)

        monkeypatch.setattr(checker, "LOOK_FOR_PREVIOUS_CHECKS", False)

        monkeypatch.setattr(
            setup,
            "set_toolchain",
            lambda *args: pytest.fail("pipeline selected shared aliases"),
        )

        monkeypatch.setattr(
            setup,
            "reset_toolchain",
            lambda *args: pytest.fail("pipeline reset shared aliases"),
        )

        assert (
            checker.check_block(block, str(metadata), True, True, 37, True, reuse)
            is False
        )
        assert seen == [
            (
                block,
                str(metadata),
                True,
                True,
                37,
                True,
                False if reuse is None else reuse,
            )
        ]
        assert (
            Path.cwd() == caller
            and dict(os.environ) == parent_environment
            and _links(root) == aliases
        )

    @pytest.mark.parametrize("field", ["classes", "compiler_switches", "text"])
    def test_queued_stale_declarations_fail_before_any_tool_probe(
        self, tool_roots, tmp_path, monkeypatch, field
    ):
        store, source, reference, metadata, block = stored(tmp_path)
        for family in COMMANDS:
            setattr(block, family + "_version", ["default", OLD])
        block.to_json_file(str(metadata))
        store.replace_source(
            str(source), inventory.digest(source.read_bytes()), [reference], True
        )
        queued = copy.deepcopy(block)
        if field == "text":
            block.text += "\n/* New declaration body. */"
        else:
            getattr(block, field).append("changed declaration")
        block.to_json_file(str(metadata))
        store.replace_source(
            str(source), inventory.digest(source.read_bytes()), [reference], True
        )
        before = store.catalog.sources()

        monkeypatch.setattr(
            checker.S,
            "check_output",
            lambda *args, **kwargs: pytest.fail("stale queued work probed a tool"),
        )
        caller = Path.cwd()

        with pytest.raises(
            catalog.ConflictError, match="Queued block declarations changed"
        ):
            checker.check_block(queued, str(metadata))

        assert Path.cwd() == caller and store.catalog.sources() == before
        assert store.catalog.result(reference) is None
        # Matching current declarations remain an admissible session.

        assert inventory.CheckSession(
            str(metadata), expected_block=block
        ).token == store.catalog.token(reference)

    @pytest.mark.parametrize(
        "default_version,banner",
        [
            (OLD, "unknown banner"),
            (NEW, "unknown banner"),
            (OLD, "0.0w"),
            (NEW, "0.0w"),
        ],
    )
    def test_proof_switches_follow_actual_configured_default_not_saved_metadata(
        self, tool_roots, tmp_path, monkeypatch, default_version, banner
    ):
        block = _block()
        block.buttons = ["prove"]
        block.compile_it = block.run_it = False
        block.prove_it = True
        block.classes = ["nosyntax-check"]
        block.source_files = ["main.adb"]
        block.project_filename = block.spark_project_filename = "example.gpr"
        block.gnatprove_version = ["default", OLD if default_version == NEW else NEW]
        info.DEFAULT_VERSION["gnatprove"] = default_version
        (tmp_path / "main.adb").write_text(block.text)
        (tmp_path / "example.gpr").write_text("project Example is end Example;\n")
        metadata = tmp_path / "block_info.json"
        block.to_json_file(str(metadata))
        commands = []

        def run(arguments, **options):
            commands.append((arguments, options["env"]))
            if "--version" in arguments:
                if Path(arguments[0]).name == "gnatprove":
                    return (banner + "\n").encode()
                return ("observed " + Path(arguments[0]).name + "\n").encode()
            return b""

        monkeypatch.setattr(checker.S, "check_output", run)
        monkeypatch.chdir(tmp_path)

        assert checker.check_block(block, str(metadata)) is False
        proof = [
            arguments
            for arguments, _ in commands
            if Path(arguments[0]).name == "gnatprove" and "--level=0" in arguments
        ]

        assert len(proof) == 1
        expected = (
            {"--checks-as-errors", "--no-axiom-guard"}
            if default_version == OLD
            else {"--checks-as-errors=on", "--function-sandboxing=off"}
        )
        rejected = (
            {"--checks-as-errors=on", "--function-sandboxing=off"}
            if default_version == OLD
            else {"--checks-as-errors", "--no-axiom-guard"}
        )

        assert expected.issubset(proof[0]) and rejected.isdisjoint(proof[0])
        assert (
            str(
                Path(info.TOOLCHAIN_PATH["root"])
                / "gnatprove"
                / default_version
                / "bin"
                / "gnatprove"
            )
            == proof[0][0]
        )
        envs = [env for _, env in commands]

        assert envs and all(env is envs[0] for env in envs)
        saved = checks.BlockCheck.from_json_file(
            str(metadata.with_name("block_checks.json"))
        )

        assert saved is not None and saved.checks["PROVE"].status_ok is True

    @pytest.mark.parametrize(
        "configured,measured",
        [("16.unavailable", "12.1.0"), ("12.unavailable", "16.1.0")],
    )
    def test_ambient_prover_fallback_uses_measured_major_for_proof_switches(
        self, tool_roots, tmp_path, monkeypatch, configured, measured
    ):
        root, _ = tool_roots
        block = _block()
        block.buttons = ["prove"]
        block.compile_it = block.run_it = False
        block.prove_it = True
        block.classes = ["nosyntax-check"]
        block.source_files = ["main.adb"]
        block.spark_project_filename = "example.gpr"
        block.gnatprove_version = ["default", configured]
        info.DEFAULT_VERSION["gnatprove"] = configured
        ambient = root / "ambient" / "gnatprove"
        install_tool(ambient, "GNATprove " + measured)
        (tmp_path / "main.adb").write_text(block.text)
        (tmp_path / "example.gpr").write_text("project Example is end Example;\n")
        metadata = tmp_path / "block_info.json"
        block.to_json_file(str(metadata))
        original = checker.S.check_output
        proof = []

        def run(arguments, **options):
            if "--version" in arguments:
                return original(arguments, **options)
            if Path(arguments[0]).name == "gnatprove":
                proof.append((arguments, dict(options["env"])))
            return b""

        monkeypatch.setattr(checker.S, "check_output", run)
        monkeypatch.chdir(tmp_path)

        assert checker.check_block(block, str(metadata)) is False
        assert len(proof) == 2
        clean, (arguments, env) = proof
        assert clean == ((str(ambient), "-P", "example.gpr", "--clean"), env)
        assert Path(arguments[0]) == ambient

        assert setup.executable("gnatprove", env) == str(ambient)
        assert ("--no-axiom-guard" in arguments) is measured.startswith("12")
        assert ("--function-sandboxing=off" in arguments) is measured.startswith("16")
        saved = checks.BlockCheck.from_json_file(
            str(metadata.with_name("block_checks.json"))
        )

        assert (
            saved is not None
            and saved.checks["PROVE"].version == "GNATprove " + measured
        )


# ---------------------------------------------------------------------------
# Validating configured toolchain environments
# ---------------------------------------------------------------------------

class TestEnvironmentValidation:
    @pytest.mark.parametrize("api", ["version", "environment"])
    def test_lazy_configuration_uses_current_defaults_once(
        self, tool_roots, monkeypatch, api
    ):
        root, paths = tool_roots
        expected_paths = dict(info.TOOLCHAIN_PATH)
        before_links, before_environment = _links(root), dict(os.environ)
        initialized = []

        def initialize():
            initialized.append(True)
            info.TOOLCHAIN_PATH.update(expected_paths)

        monkeypatch.setattr(info, "TOOLCHAIN_PATH", {})

        monkeypatch.setattr(info, "init_toolchain_info", initialize)
        block = _block()
        if api == "version":
            assert setup.version(block, "gnat") == NEW
        else:
            with setup.environment(block, ("gcc",)) as environment:
                assert setup.executable("gcc", environment) == str(
                    paths[("gnat", NEW, "gcc")]
                )

        assert setup.version(block, "gnat") == NEW and initialized == [True]
        assert _links(root) == before_links and dict(os.environ) == before_environment

    @pytest.mark.parametrize(
        "selection", [None, "default", ["default"], ["default", 42]]
    )
    def test_invalid_selection_is_named_without_mutating_tools(
        self, tool_roots, selection
    ):
        root, _ = tool_roots
        before_links, before_environment = _links(root), dict(os.environ)
        block = _block()
        setattr(block, "gnat_version", selection)

        with pytest.raises(ValueError, match="Invalid toolchain selection: gnat"):
            setup.version(block, "gnat")

        assert _links(root) == before_links and dict(os.environ) == before_environment

    @pytest.mark.parametrize("version", ["../elsewhere", ".", "..", "/outside/tools"])
    def test_invalid_version_path_cannot_enter_tool_context(self, tool_roots, version):
        root, _ = tool_roots
        before_links, before_environment = _links(root), dict(os.environ)
        block = _block()
        block.gnat_version = ["selected", version]

        with pytest.raises(ValueError, match="Invalid toolchain version"):
            with setup.environment(block):
                pytest.fail("invalid version entered a subprocess environment")

        assert _links(root) == before_links and dict(os.environ) == before_environment

    def test_required_missing_default_command_cannot_use_other_family_decoy(
        self, tool_roots, monkeypatch
    ):
        root, paths = tool_roots
        paths[("gnat", NEW, "gcc")].unlink()
        (root / "ambient" / "gcc").unlink()
        monkeypatch.setenv("PATH", str(root / "ambient"))
        before_links, before_environment = _links(root), dict(os.environ)

        assert (root / "gnatprove" / NEW / "bin" / "gcc").is_file()

        with pytest.raises(FileNotFoundError, match="Tool is unavailable: gcc"):
            with setup.environment(_block(), ("gcc",)):
                pytest.fail("missing compiler entered a subprocess environment")

        assert _links(root) == before_links and dict(os.environ) == before_environment
