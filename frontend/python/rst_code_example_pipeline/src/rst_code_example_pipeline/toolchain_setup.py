#! /usr/bin/env python3

"""Prepare tool choices for subprocesses without changing the calling environment.

[environment()](toolchain_setup.py) copies
[os.environ](https://docs.python.org/3/library/os.html#os.environ) and creates
temporary command links so tool probes and commands resolve the same installed
executables. It uses each [CodeBlock](blocks.py)'s requested versions and the
installation paths/defaults in [toolchain_info](toolchain_info.py). Its three
tool families are GNAT (gcc, gnat, gnatchop), GNATprove (gnatprove), and
GPRbuild (gprbuild, gprclean). The [tool
descriptions](../../README.md#set-up-the-tools) introduce their roles.
[version()](toolchain_setup.py) returns a configured release label;
[executable()](toolchain_setup.py) resolves an actual path.

The pipeline uses environment() for its subprocesses. The older
[set_toolchain()](toolchain_setup.py) and
[reset_toolchain()](toolchain_setup.py) remain explicit APIs that change shared
selected-tool links.
"""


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
    """Return the configured release label for one block's tool family.

    block supplies the family's selection pair through gnat_version,
    gnatprove_version, or gprbuild_version. family must be gnat, gnatprove, or
    gprbuild. A pair beginning with "default" uses the current DEFAULT_VERSION
    entry, or an empty string when that entry is absent. Other pairs use their
    second string as the requested label. The label identifies a configured
    installation directory; it is not a measured executable version banner.

    The function initializes [toolchain_info](toolchain_info.py) if its root
    path is absent. A selection that is not a two-string list or tuple raises
    ValueError; unknown attributes or configuration errors also propagate. The
    function runs no tool and changes no shared links.
    """
    if "root" not in info.TOOLCHAIN_PATH:
        info.init_toolchain_info()
    selection = getattr(block, family + "_version")
    if (not isinstance(selection, (list, tuple)) or len(selection) != 2 or
            any(not isinstance(value, str) for value in selection)):
        raise ValueError("Invalid toolchain selection: " + family)
    return (info.DEFAULT_VERSION.get(family, "") if selection[0] == "default"
            else selection[1])


def executable(command: str, env: Mapping[str, str] | None = None) -> str | None:
    """Return a command's resolved executable path, or None when it cannot be
    found.

    command is an executable name or path accepted by
    [shutil.which()](https://docs.python.org/3/library/shutil.html#shutil.which).
    With env, lookup uses that mapping's PATH (an empty search path when
    missing). None uses the caller's process search path. The function resolves
    symbolic links in a found path, so temporary link names are not recorded as
    tool identity. It neither creates an environment nor probes a version.
    Path-resolution errors can propagate. Keep a supplied temporary environment
    usable during lookup.
    """
    path = shutil.which(command, path=env.get("PATH", "") if env is not None else None)
    return str(Path(path).resolve()) if path is not None else None


@contextmanager
def environment(block: blocks.CodeBlock,
                commands: tuple[str, ...] = ()) -> Iterator[dict[str, str]]:
    """Yield subprocess variables and temporary links for the block's tool
    choices.

    Use this [context
    manager](https://docs.python.org/3/library/contextlib.html#contextlib.contextmanager)
    in a with statement and keep subprocesses inside its body. The context
    removes its temporary command directory on exit.

    Args:
        block (blocks.CodeBlock): Family selections used by [version()](toolchain_setup.py).
            Default selections use the current configured labels. An explicit
            selection requires its family/version/bin directory and every known
            command in that family, even if commands requests another family's tool.
        commands (tuple[str, ...]): Required command names, defaulting to none.
            The known names are gcc, gnat, gnatchop, gnatprove, gprbuild, and gprclean.
            A required unresolved name raises FileNotFoundError.

    The function initializes [toolchain_info](toolchain_info.py) if needed and
    copies os.environ. It removes inherited
    [PATH](https://pubs.opengroup.org/onlinepubs/9799919799/basedefs/V1_chap08.html#tag_08_03)
    entries at or below the configured shared selected/default paths after
    making those entries absolute. For each family it uses executable files in
    its configured directory. An unavailable default command can instead use
    the remaining inherited search path; an explicit selection never uses that
    fallback. Missing selected directories or commands raise FileNotFoundError.
    Missing unrequested default commands alone do not prevent yielding an
    environment.

    The yielded dictionary's PATH begins with a temporary directory containing
    links to the resolved commands, followed by available configured tool
    directories and the remaining inherited path. Thus an external driver
    searching PATH finds the same named tools as the probes. An external tool's
    private absolute paths remain outside this search policy. Resolve
    identities with [executable()](toolchain_setup.py), rather than storing
    temporary link names.

    The function changes neither os.environ nor shared selected/default links
    and installs no tools. Invalid version labels, configuration, path
    inspection, link creation, and temporary-directory cleanup can raise
    errors. This context does not terminate a subprocess that outlives its
    body.
    """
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
    """Replace shared selected-family links for an explicit legacy caller.

    block supplies requested family selections. The function initializes
    [toolchain_info](toolchain_info.py) if necessary, calls
    [reset_toolchain()](toolchain_setup.py), creates the configured selected
    directory if missing, then links explicitly selected families to
    root/family/version. Default selections get no new link. The function does
    not verify that targets exist or install tools. It returns None;
    configuration and file-operation errors propagate after some shared links
    may already have changed. The pipeline instead uses
    [environment()](toolchain_setup.py), which creates private temporary links.
    """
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
    """Unlink existing shared selected-family paths, including dangling symlinks.

    The caller must first initialize [toolchain_info](toolchain_info.py). The
    function examines gnat, gnatprove, and gprbuild below its selected
    directory and unlinks any existing path or symbolic link. It returns None
    and creates nothing. Missing configuration keys and unlink errors
    propagate; a real directory at one of those paths cannot be removed by
    unlink. Earlier removals are not restored after a failure. Pipeline
    subprocesses use [environment()](toolchain_setup.py) instead of this shared
    filesystem operation.
    """
    selected_folders = [info.TOOLCHAIN_PATH['selected'] + '/gnat',
                        info.TOOLCHAIN_PATH['selected'] + '/gnatprove',
                        info.TOOLCHAIN_PATH['selected'] + '/gprbuild']

    for f in selected_folders:
        if os.path.lexists(f):
            os.unlink(f)
