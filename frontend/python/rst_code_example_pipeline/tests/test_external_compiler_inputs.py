"""Retained extraction and checking must agree with a clean build after an external edit."""

import sysconfig

import pytest

from .identity_helpers import check_command, extract_command, section, simple_program


@pytest.mark.toolchain
def test_changed_header_on_search_path_reaches_the_real_compiler(tmp_path, monkeypatch):
    header = tmp_path / "answer.h"
    header.write_text("#define ANSWER 1\n")
    monkeypatch.setenv("CPATH", str(tmp_path))
    source = tmp_path / "chapter.rst"
    source.write_text(section(
        "!main.c\n#include <answer.h>\nint a[ANSWER == 1 ? 1 : -1];",
        button="no_button"))
    warm, clean = tmp_path / "warm", tmp_path / "clean"
    assert extract_command(source, warm).returncode == 0
    assert check_command(build=warm, cwd=tmp_path).returncode == 0
    reused = check_command(build=warm, verbose=True, cwd=tmp_path)
    assert reused.returncode == 0 and "already checked" in reused.stdout

    header.write_text("#define ANSWER 2\n")
    assert extract_command(source, clean).returncode == 0
    for build in (warm, clean):
        result = check_command(build=build, verbose=True, cwd=tmp_path)
        assert result.returncode == 1, result.stdout + result.stderr
        assert "Failed to syntax check" in result.stdout
        assert "already checked" not in result.stdout


@pytest.mark.toolchain
@pytest.mark.parametrize("switch", ["-gnatec", "-gnatec=", "-gnataec="])
def test_changed_configuration_reaches_real_gnatchop(tmp_path, switch):
    config = tmp_path / "external.adc"
    config.write_text("pragma Assertion_Policy (Check);\n")
    source = tmp_path / "chapter.rst"
    source.write_text(
        f".. code:: ada project=Demo switches=Compiler({switch}{config}) no_button\n"
        "\n   procedure Demo is begin null; end Demo;\n\nProse.\n")
    warm = tmp_path / "warm"
    original = extract_command(source, warm)
    assert original.returncode == 0, original.stdout + original.stderr
    config.write_text("Not a configuration pragma;\n")
    for build in (warm, tmp_path / "clean"):
        result = extract_command(source, build)
        assert result.returncode != 0, result.stdout + result.stderr
        assert "external.adc" in result.stdout + result.stderr

@pytest.mark.toolchain
def test_changed_linker_script_only_affects_examples_that_link(tmp_path, monkeypatch):
    libs = tmp_path / "libraries"
    libs.mkdir()
    monkeypatch.setenv("LIBRARY_PATH", str(libs))
    source = tmp_path / "chapter.rst"
    for button in ("compile_button", "run_button"):
        source.write_text(section(simple_program(), button=button))
        warm = tmp_path / button
        assert extract_command(source, warm).returncode == 0
        assert check_command(build=warm, cwd=tmp_path).returncode == 0
        control = check_command(build=warm, verbose=True, cwd=tmp_path)
        assert control.returncode == 0
        assert ("already checked" in control.stdout) == (button == "compile_button")

    # GNU/Linux compilers can put the multiarch directory ahead of its parent.
    directories = [libs]
    multiarch = sysconfig.get_config_var("MULTIARCH")
    if multiarch:
        (libs / multiarch).mkdir()
        directories.append(libs / multiarch)
    for directory in directories:
        (directory / "libc.so").write_text("INPUT(libexample_missing.a)\n")

    clean = tmp_path / "clean"
    assert extract_command(source, clean).returncode == 0
    for build in (warm, clean):
        result = check_command(build=build, verbose=True, cwd=tmp_path)
        assert result.returncode == 1, result.stdout + result.stderr
        assert "Failed to compile" in result.stdout
