#! /usr/bin/env python3

"""
This program will check all the code blocks from all projects.
"""

import argparse
import os
import glob
from pathlib import Path

from . import blocks
from . import check_code_block
from . import constants
from . import extract_projects
from . import fmt_utils
from . import identities

verbose: bool = False
all_diagnostics: bool = False
max_columns: int = 0 # no check for max. columns
force_checks: bool = False


def get_blocks(json_files_regex_list: list[str],
               skipped: list[str] | None = None,
               literal: bool = False,
               expected_sources: dict[str, str] | None = None) -> dict[str, list[tuple[blocks.CodeBlock, str]]]:
    projects: dict[str, list[tuple[blocks.CodeBlock, str]]] = dict()

    for json_regex in json_files_regex_list:
        files = [json_regex] if literal else glob.iglob(json_regex, recursive=True)
        for json_file in files:
            json_file_path = os.path.abspath(json_file)
            b = blocks.CodeBlock.from_json_file(json_file_path)

            if b is None:
                print("ERROR: Could not load block info from {}".format(json_file_path))
                if skipped is not None:
                    skipped.append(json_file_path)
                continue

            if b.project is None:
                print("ERROR: Block has no project in {}".format(json_file_path))
                if skipped is not None:
                    skipped.append(json_file_path)
                continue

            if expected_sources is not None:
                try:
                    matches = (isinstance(b.rst_file, str) and
                               identities.source_path(b.rst_file) ==
                               expected_sources[json_file_path])
                except (OSError, ValueError):
                    matches = False
                if not matches:
                    print("ERROR: Record source does not match selection in " + json_file_path)
                    if skipped is not None:
                        skipped.append(json_file_path)
                    continue

            if not b.project in projects:
                projects[b.project] = list()
            projects[b.project].append((b, json_file_path))

    return projects


def get_projects(build_dir: str, projects_list_file: str | None = None,
                 skipped: list[str] | None = None) -> dict[str, list[tuple[blocks.CodeBlock, str]]]:
    json_files_regex_list: list[str] = list()

    os.chdir(build_dir)

    if projects_list_file is not None:
        try:
            extracted_projects = \
                extract_projects.ProjectsList.from_json_file(projects_list_file)
        except (OSError, ValueError, TypeError) as error:
            print("ERROR: Could not load project selection from {}: {}".format(
                projects_list_file, error))
            if skipped is not None:
                skipped.append(projects_list_file)
            return {}

        if extracted_projects:
            if extracted_projects.records is not None:
                root = Path.cwd()
                paths: dict[str, str] = {}
                for source, references in extracted_projects.records.items():
                    for reference in references:
                        try:
                            path = (root / reference).resolve()
                            normalized_source = identities.source_path(source)
                            if not path.is_relative_to(root):
                                raise ValueError("record escapes build directory")
                            previous = paths.get(str(path))
                            if previous is not None and previous != normalized_source:
                                raise ValueError("record belongs to conflicting sources")
                            paths[str(path)] = normalized_source
                        except (OSError, ValueError) as error:
                            print("ERROR: Invalid selected record {}: {}".format(
                                reference, error))
                            if skipped is not None:
                                skipped.append(reference)
                return get_blocks(list(paths), skipped, literal=True,
                                  expected_sources=paths)
            for prj in extracted_projects.projects:
                json_files_regex_list.append(extract_projects.get_project_dir(prj) +
                                            "/**/" + constants.BLOCK_INFO_FILENAME)
        else:
            print("WARNING: no projects found in file: " + projects_list_file)
    else:
        json_files_regex_list.append("./**/" + constants.BLOCK_INFO_FILENAME)

    projects = get_blocks(json_files_regex_list, skipped)

    return projects


def check_block(block: blocks.CodeBlock, json_file: str) -> bool:
    has_error = check_code_block.check_block(
        block, json_file, verbose, all_diagnostics, max_columns,
        force_checks)

    return has_error


def check_projects(build_dir: str, projects_list_file: str | None = None) -> bool:

    check_error = False

    work_dir = os.getcwd()

    # Every skip above describes a block that was not checked -- one whose
    # info file could not be read, and one that names no project.  Reporting
    # either and then exiting 0 would claim a clean run over an example
    # nothing looked at.
    skipped: list[str] = []

    projects = get_projects(build_dir, projects_list_file, skipped)

    if skipped:
        check_error = True

    for project in projects:

        if verbose:
            print(fmt_utils.header("Checking project {}".format(project)))
            print("Number of code blocks: {}".format(len(projects[project])))

        for block, json_file in projects[project]:

            if not block.active:
                continue

            os.chdir(work_dir)  # change to work directory using absolute path

            has_error = check_block(block, json_file)

            if has_error:
                check_error = True

        os.chdir(work_dir)

    os.chdir(work_dir)
    return check_error


if __name__ == "__main__":  # pragma: no cover
    import argparse

    # prog is the name this command is installed under. Without it,
    # argparse derives a name long enough that the usage line has to
    # be broken after it, leaving every option on its own deeply
    # indented line.
    parser = argparse.ArgumentParser(prog='check-code',
                                     description=__doc__)
    parser.add_argument('--build-dir', '-B', type=str, default=None,
                        help='Dir in which to build code')
    parser.add_argument('--extracted_projects', type=str, default=None,
                        help='JSON file containing list of extracted projects')
    parser.add_argument('--verbose', '-v', action='store_true',
                        help='Show more information')
    parser.add_argument('--all-diagnostics', '-A', action='store_true')
    parser.add_argument('--max-columns', type=int, default=0)
    parser.add_argument('--force', '-f', action='store_true',
                        help="Force checks even if previous check exists.")

    args = parser.parse_args()

    verbose = args.verbose
    all_diagnostics = args.all_diagnostics
    max_columns = args.max_columns
    force_checks = args.force
    extracted_projects = args.extracted_projects

    if args.build_dir is None and \
        extracted_projects is None:
        print("ERROR: at least --extracted_projects or --build-dir should be specified (or both).")
        exit(1)

    if extracted_projects:
        extracted_projects = os.path.abspath(extracted_projects)

    if args.build_dir:
        build_dir = os.path.abspath(args.build_dir)
    else:
        build_dir = os.path.dirname(extracted_projects)
        if build_dir == '': ## Special case: no directory in path
            build_dir = os.getcwd()
        if verbose:
            print("Build directory is set to: " + build_dir)

    test_error = check_projects(build_dir, extracted_projects)

    if test_error:
        fmt_utils.simple_error("TEST ERROR")
        exit(1)
    elif verbose:
        fmt_utils.simple_success("TEST SUCCESS")

