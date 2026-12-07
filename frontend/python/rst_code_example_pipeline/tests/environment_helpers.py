"""Private observable command families with static executable fixtures."""

import json
import os
from pathlib import Path
import shutil

import pytest

from rst_code_example_pipeline import toolchain_info as info
from rst_code_example_pipeline.blocks import CodeBlock

WORKER = Path(__file__).parent / "process_support" / "environment_tool.py"

COMMANDS = {
    "gnat": ("gcc", "gnat", "gnatchop"),
    "gprbuild": ("gprbuild", "gprclean"),
    "gnatprove": ("gnatprove",),
}
OLD, NEW = "12.fixture", "16.fixture"


def block(language="ada", selected=False):
    selector = ["selected", OLD] if selected else ["default", "obsolete-metadata"]
    return CodeBlock(
        rst_file="lesson.rst",
        line_start=1,
        line_end=8,
        text="procedure Main is begin null; end Main;",
        language=language,
        project="Example",
        main_file=None,
        gnat_version=list(selector),
        gnatprove_version=list(selector),
        gprbuild_version=list(selector),
        compiler_switches=[],
        classes=[],
        manual_chop=language == "c",
        buttons=["run", "prove"],
    )


def install_tool(path, identity, *, mode="identity"):
    path.parent.mkdir(parents=True, exist_ok=True)
    shutil.copyfile(WORKER, path)
    path.chmod(0o755)
    path.with_name(path.name + ".json").write_text(
        json.dumps({"identity": identity, "mode": mode})
    )


@pytest.fixture
def tool_roots(tmp_path, monkeypatch):
    """Every command has an independently observable family/version identity."""
    root = tmp_path / "tool roots with spaces"
    selected, default, ambient = root / "selected", root / "default", root / "ambient"
    selected.mkdir(parents=True)
    default.mkdir()
    ambient.mkdir()
    paths = {}
    for family, commands in COMMANDS.items():
        for version in (OLD, NEW):
            for command in commands:
                path = root / family / version / "bin" / command
                identity = family + "/" + version + "/" + command
                install_tool(path, identity)
                paths[(family, version, command)] = path
        (selected / family).symlink_to(root / family / OLD, target_is_directory=True)
        (default / family).symlink_to(root / family / NEW, target_is_directory=True)
    # A family can bundle another family's command. Its mere PATH precedence
    # must not override the independently requested compiler or builder.
    install_tool(root / "gnat" / OLD / "bin" / "gprbuild", "wrong-bundled-builder")
    install_tool(root / "gnatprove" / NEW / "bin" / "gcc", "wrong-bundled-compiler")
    for command in {name for commands in COMMANDS.values() for name in commands}:
        install_tool(ambient / command, "ambient-decoy-" + command)
    monkeypatch.setattr(
        info,
        "TOOLCHAIN_PATH",
        {"root": str(root), "selected": str(selected), "default": str(default)},
    )
    monkeypatch.setattr(info, "TOOLCHAINS", {family: [OLD, NEW] for family in COMMANDS})
    monkeypatch.setattr(info, "DEFAULT_VERSION", {family: NEW for family in COMMANDS})
    original = os.environ["PATH"]
    aliases = [str(selected / family / "bin") for family in COMMANDS]
    aliases += [str(default / family / "bin") for family in COMMANDS]
    monkeypatch.setenv("PATH", os.pathsep.join([str(ambient), *aliases, original]))
    return root, paths


def links(root):
    return {
        str(path): (os.readlink(path), path.lstat().st_ino)
        for directory in (root / "selected", root / "default")
        for path in directory.iterdir()
    }
