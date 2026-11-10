"""Private installed-tool fixtures for tests that observe real subprocesses."""

import os
from pathlib import Path
import shutil

from rst_code_example_pipeline import toolchain_info

PROCESS_SUPPORT = Path(__file__).parent / "process_support"


def configured_tool_environment(directory, gnat_overrides):
    """Mirror the configured installation and replace named GNAT tools.

    Companions and runtime libraries remain available through links to the
    installed version. Every substituted executable belongs to the test.
    A checked-in startup module selects the private root for child commands.
    """
    toolchain_info.init_toolchain_info()
    original = Path(toolchain_info.TOOLCHAIN_PATH["root"])
    root = directory / "configured-tools"

    for family in ("gnat", "gnatprove", "gprbuild"):
        version = toolchain_info.DEFAULT_VERSION[family]
        installed = original / family / version
        assert installed.is_dir(), f"configured installation is missing: {installed}"

        destination = root / family / version
        destination.parent.mkdir(parents=True)

        if family != "gnat":
            destination.symlink_to(installed, target_is_directory=True)
            continue

        binary = destination / "bin"
        binary.mkdir(parents=True)

        for item in installed.iterdir():
            if item.name != "bin":
                (destination / item.name).symlink_to(
                    item, target_is_directory=item.is_dir()
                )

        installed_commands = {item.name for item in (installed / "bin").iterdir()}
        assert set(gnat_overrides).issubset(installed_commands)

        for item in (installed / "bin").iterdir():
            chosen = gnat_overrides.get(item.name, item)
            (binary / item.name).symlink_to(chosen, target_is_directory=chosen.is_dir())

    startup = str(PROCESS_SUPPORT / "startup")
    inherited_pythonpath = os.environ.get("PYTHONPATH")
    pythonpath = startup
    if inherited_pythonpath:
        pythonpath += os.pathsep + inherited_pythonpath

    return dict(
        os.environ,
        PIPELINE_TEST_TOOLCHAIN_ROOT=str(root),
        PYTHONPATH=pythonpath,
    )


def delegating_chopper(directory):
    toolchain_info.init_toolchain_info()
    real = (
        Path(toolchain_info.TOOLCHAIN_PATH["root"])
        / "gnat"
        / toolchain_info.DEFAULT_VERSION["gnat"]
        / "bin"
        / "gnatchop"
    )

    assert real.is_file()

    counter = directory / "chop-calls.jsonl"
    wrapper = directory / "gnatchop"
    shutil.copyfile(PROCESS_SUPPORT / "chopper_proxy.py", wrapper)
    wrapper.chmod(0o755)
    environment = configured_tool_environment(directory, {"gnatchop": wrapper})
    environment.update(
        PIPELINE_TEST_REAL_CHOPPER=str(real),
        PIPELINE_TEST_CHOPPER_CALLS=str(counter),
    )

    return environment, counter
