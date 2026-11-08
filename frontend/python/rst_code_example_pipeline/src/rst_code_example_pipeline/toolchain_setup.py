#! /usr/bin/env python3

import os
import re
from collections.abc import Iterator, Mapping
from contextlib import contextmanager
from pathlib import Path
import shutil
import tempfile

from . import blocks
from . import toolchain_info as info


COMMANDS = {
    "gnat": ("gcc", "gnat", "gnatchop"),
    "gnatprove": ("gnatprove",),
    "gprbuild": ("gprbuild", "gprclean"),
}


def version(block: blocks.CodeBlock, family: str) -> str:
    if "root" not in info.TOOLCHAIN_PATH:
        info.init_toolchain_info()
    selection = getattr(block, family + "_version")
    if (not isinstance(selection, (list, tuple)) or len(selection) != 2 or
            any(not isinstance(value, str) for value in selection)):
        raise ValueError("Invalid toolchain selection: " + family)
    return (info.DEFAULT_VERSION.get(family, "") if selection[0] == "default"
            else selection[1])


def executable(command: str, env: Mapping[str, str] | None = None) -> str | None:
    path = shutil.which(command, path=env.get("PATH", "") if env is not None else None)
    return str(Path(path).resolve()) if path is not None else None


@contextmanager
def environment(block: blocks.CodeBlock,
                commands: tuple[str, ...] = ()) -> Iterator[dict[str, str]]:
    if "root" not in info.TOOLCHAIN_PATH:
        info.init_toolchain_info()
    env = dict(os.environ)
    aliases = [Path(info.TOOLCHAIN_PATH[name]).absolute()
               for name in ("selected", "default") if name in info.TOOLCHAIN_PATH]
    remaining = []
    for entry in env.get("PATH", os.defpath).split(os.pathsep):
        path = Path(entry or ".").absolute()
        if not any(path.is_relative_to(alias) for alias in aliases):
            remaining.append(str(path))
    ambient = os.pathsep.join(remaining)
    binaries: dict[str, str] = {}
    directories: list[str] = []
    for family, names in COMMANDS.items():
        selected = getattr(block, family + "_version")[0] != "default"
        selected_version = version(block, family)
        if (selected_version and (Path(selected_version).name != selected_version or
                                  selected_version in (".", ".."))):
            raise ValueError("Invalid toolchain version: " + selected_version)
        directory = Path(info.TOOLCHAIN_PATH["root"]) / family / selected_version / "bin"
        available = bool(selected_version) and directory.is_dir()
        if selected and not available:
            raise FileNotFoundError("Selected toolchain is unavailable: " + str(directory))
        if available:
            directories.append(str(directory.resolve()))
        for name in names:
            candidate = directory / name
            if available and candidate.is_file() and os.access(candidate, os.X_OK):
                binaries[name] = str(candidate.resolve())
            elif selected:
                raise FileNotFoundError("Selected tool is unavailable: " + str(candidate))
            else:
                fallback = shutil.which(name, path=ambient)
                if fallback is not None:
                    binaries[name] = str(Path(fallback).resolve())
    for command in commands:
        if command not in binaries:
            raise FileNotFoundError("Tool is unavailable: " + command)
    with tempfile.TemporaryDirectory(prefix="rst-pipeline-tools-") as temporary:
        for name, path in binaries.items():
            os.symlink(path, Path(temporary) / name)
        env["PATH"] = os.pathsep.join([temporary, *directories, *remaining])
        yield env

def set_toolchain(block: blocks.CodeBlock) -> None:

    # Init toolchain info if not initialized
    if not 'root' in info.TOOLCHAIN_PATH:
        info.init_toolchain_info()

    # Reset toolchain to ensure that no toolchain exists in the "select" folder
    reset_toolchain()

    # Create "selected" folder if it doesn't exist
    selected_path = info.TOOLCHAIN_PATH['selected']
    os.makedirs(selected_path,
                mode=0o777,
                exist_ok=True)

    if block.gnat_version[0] != "default":
        ver = block.gnat_version[1]

        os.symlink(info.TOOLCHAIN_PATH['root']     + '/gnat/' + ver,
                   info.TOOLCHAIN_PATH['selected'] + '/gnat')

    if block.gnatprove_version[0] != "default":
        ver = block.gnatprove_version[1]

        os.symlink(info.TOOLCHAIN_PATH['root']     + '/gnatprove/' + ver,
                   info.TOOLCHAIN_PATH['selected'] + '/gnatprove')

    if block.gprbuild_version[0] != "default":
        ver = block.gprbuild_version[1]

        os.symlink(info.TOOLCHAIN_PATH['root']     + '/gprbuild/' + ver,
                   info.TOOLCHAIN_PATH['selected'] + '/gprbuild')

def reset_toolchain() -> None:
    selected_folders = [info.TOOLCHAIN_PATH['selected'] + '/gnat',
                        info.TOOLCHAIN_PATH['selected'] + '/gnatprove',
                        info.TOOLCHAIN_PATH['selected'] + '/gprbuild']

    for f in selected_folders:
        if os.path.lexists(f):
            os.unlink(f)
