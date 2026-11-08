#! /usr/bin/env python3

"""Check extracted examples selected from a build directory.
The check-code command uses check_projects() to find saved block descriptions
and run their requested checks. A selection containing record paths limits
checking to those exact records; the command verifies their source filenames
and rejects references outside the build directory. Repeated paths are
considered once and an empty record selection checks nothing. With an older
project-only selection, the command scans the named project directories.
With no selection argument, it scans all block_info.json files below the
build directory.
Inactive blocks are skipped. Reported discovery errors and failed checks make
the command fail; unhandled errors can also terminate it.
A missing or nonregular explicit selection is an error. Selections with
source descriptions require the metadata file's saved byte digest to match.
The command validates existing inventory state before discovery and records
descriptive checking summaries without using them to decide cache reuse.
After checking without discovery or result-recording errors, it refreshes a
nonempty enriched selection from inventory. Reused results keep their
original checking times.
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
from . import inventory
from . import toolchain_setup

verbose: bool = False
all_diagnostics: bool = False
max_columns: int = 0 # no check for max. columns
force_checks: bool = False


def get_blocks(json_files_regex_list: list[str],
               skipped: list[str] | None = None,
               literal: bool = False,
               expected_sources: dict[str, str] | None = None,
               expected_records: dict[str, dict] | None = None) -> dict[str, list[tuple[blocks.CodeBlock, str]]]:
    """Load block descriptions and group them by their declared project.

    Args:
        json_files_regex_list (list[str]): Recursive file-search patterns,
            or exact filenames when literal is True.
        skipped (list[str], optional): List to which the function appends
            paths for records it cannot load, records without a project, or
            records whose source or saved metadata does not match the supplied
            expectations. Reports are also printed when this list is absent.
        literal (bool): Use filenames as given, without interpreting wildcard
            characters. A missing literal file is reported, whereas a search
            pattern with no matches supplies no records.
        expected_sources (dict[str, str], optional): Absolute record paths
            mapped to their required normalized source filenames. When supplied,
            it must contain a key for every record path considered.
        expected_records (dict[str, dict], optional): Absolute record paths
            mapped to source-inventory rows. Each must supply metadata_sha256,
            the expected digest of the block-info file's bytes. The mapping
            must contain every path considered.

    Returns:
        dict: Project names mapped to lists of (CodeBlock, absolute record
        path) pairs. Valid records are returned even if others are skipped.

    Note:
        This function does not restrict paths to a build directory;
        [get_projects()](check_projects.py) imposes that restriction for an
        explicit selection. It reports OSError, ValueError, TypeError, and
        RecursionError while loading block records and continues with others.
        An unreadable or mismatched metadata digest also skips that record.
        Missing keys in an expected mapping raise KeyError; other errors outside
        these handlers can propagate.
    """
    projects: dict[str, list[tuple[blocks.CodeBlock, str]]] = dict()

    for json_regex in json_files_regex_list:
        files = [json_regex] if literal else glob.iglob(json_regex, recursive=True)
        for json_file in files:
            json_file_path = os.path.abspath(json_file)
            try:
                b = blocks.CodeBlock.from_json_file(json_file_path)
            except (OSError, ValueError, TypeError, RecursionError) as error:
                print("ERROR: Could not load block info from {}: {}".format(json_file_path, error))
                if skipped is not None:
                    skipped.append(json_file_path)
                continue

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

            if expected_records is not None:
                expected = expected_records[json_file_path]
                try:
                    matches = inventory.digest(Path(json_file_path).read_bytes()) == expected["metadata_sha256"]
                except OSError:
                    matches = False
                if not matches:
                    print("ERROR: Record metadata does not match selection in " + json_file_path)
                    if skipped is not None:
                        skipped.append(json_file_path)
                    continue

            if not b.project in projects:
                projects[b.project] = list()
            projects[b.project].append((b, json_file_path))

    return projects


def get_projects(build_dir: str, projects_list_file: str | None = None,
                 skipped: list[str] | None = None) -> dict[str, list[tuple[blocks.CodeBlock, str]]]:
    """Find block descriptions after changing into the build directory.

    Args:
        build_dir (str): Directory containing extracted examples and any
            persistent [inventory](inventory.py).
        projects_list_file (str, optional): [ProjectsList](extract_projects.py)
            selection file. A relative path is interpreted from build_dir.
            None searches all block_info.json files below that directory.
        skipped (list[str], optional): List receiving invalid inventory or
            selection paths, invalid record references, and records skipped by
            [get_blocks()](check_projects.py). Errors are reported even when
            this list is absent.

    Returns:
        dict: Project names mapped to (CodeBlock, absolute record path) lists.
        A records mapping supplies literal paths resolved inside build_dir,
        with repeated resolved paths considered once. Each record's source
        must match its selection entry. When sources is present, its enriched
        row is looked up under the supplied reference before normalization,
        and the actual metadata bytes must match that row's metadata_sha256.
        Conflicting source or enriched entries for the same resolved path are
        reported. Valid records can be returned alongside reported errors.

        An empty records mapping returns no blocks. A projects-only selection
        makes the function search the named directories instead. No selection
        means a scan of all retained records, regardless of which paths the
        inventory currently tracks.

    Note:
        Before discovery, the function loads and validates any persistent
        inventory. Missing inventory is valid. It reports OSError, ValueError,
        TypeError, and RecursionError from inventory or selection loading,
        appends the affected path when skipped is supplied, and returns no
        records. An explicit missing or nonregular selection is also an error.
        Other discovery errors, including missing expected mapping keys, can
        propagate. The function leaves the working directory at build_dir on
        normal return and does not reset selected tools.

        The optional source-checkout [selection explanation](../../ARCHITECTURE.md#selecting-records-for-checking)
        describes the format, its producers, and inventory summaries.
    """
    json_files_regex_list: list[str] = list()
    catalog_projects: list[str] | None = None

    os.chdir(build_dir)
    try:
        source_inventory = inventory.Inventory(Path.cwd(), source_names=[])
    except (OSError, ValueError, TypeError, RecursionError) as error:
        print("ERROR: Could not load source inventory: " + str(error))
        if skipped is not None:
            skipped.append(str(Path.cwd() / ".rst_pipeline" / "inventory.json"))
        return {}

    if projects_list_file is not None:
        try:
            extracted_projects = \
                extract_projects.ProjectsList.from_json_file(projects_list_file)
            if extracted_projects is None:
                raise ValueError("project selection is missing or is not a regular file")
        except (OSError, ValueError, TypeError, RecursionError) as error:
            print("ERROR: Could not load project selection from {}: {}".format(
                projects_list_file, error))
            if skipped is not None:
                skipped.append(projects_list_file)
            return {}

        if extracted_projects:
            if extracted_projects.records is not None:
                root = Path.cwd()
                paths: dict[str, str] = {}
                expected_records: dict[str, dict] | None = (
                    {} if extracted_projects.sources is not None else None)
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
                            if expected_records is not None:
                                assert extracted_projects.sources is not None
                                expected = extracted_projects.sources[normalized_source]["records"][reference]
                                previous_expected = expected_records.get(str(path))
                                if previous_expected is not None and previous_expected != expected:
                                    raise ValueError("record has conflicting enriched metadata")
                                expected_records[str(path)] = expected
                        except (OSError, ValueError) as error:
                            print("ERROR: Invalid selected record {}: {}".format(
                                reference, error))
                            if skipped is not None:
                                skipped.append(reference)
                if paths:
                    try:
                        source_inventory.adopt_legacy()
                        if source_inventory.catalog.exists:
                            current = source_inventory.catalog.records(
                                [str(Path(path).relative_to(root)) for path in paths])
                            for path, source in list(paths.items()):
                                row = current.get(Path(path).relative_to(root).as_posix())
                                if row is None or row["source"] != source:
                                    print("ERROR: Selected record is not current in catalog: " + path)
                                    if skipped is not None:
                                        skipped.append(path)
                                    paths.pop(path)
                    except (OSError, ValueError, TypeError, RecursionError) as error:
                        print("ERROR: Could not read selected catalog records: " + str(error))
                        if skipped is not None:
                            skipped.append(str(source_inventory.catalog_path))
                        return {}
                return get_blocks(list(paths), skipped, literal=True,
                                  expected_sources=paths, expected_records=expected_records)
            catalog_projects = list(extracted_projects.projects)
            for prj in extracted_projects.projects:
                json_files_regex_list.append(extract_projects.get_project_dir(prj) +
                                            "/**/" + constants.BLOCK_INFO_FILENAME)
        else:
            print("WARNING: no projects found in file: " + projects_list_file)
    else:
        json_files_regex_list.append("./**/" + constants.BLOCK_INFO_FILENAME)

    if json_files_regex_list:
        try:
            source_inventory.adopt_legacy()
            if source_inventory.catalog.exists:
                current = source_inventory.catalog.records(projects=catalog_projects)
                root = Path.cwd()
                for reference, message in source_inventory.catalog.errors(projects=catalog_projects).items():
                    path = str(root / reference)
                    print("ERROR: Legacy record could not be adopted: " + path + ": " + message)
                    if skipped is not None:
                        skipped.append(path)
                paths = {str(root / reference): row["source"] for reference, row in current.items()}
                expected = {str(root / reference): row["record"] for reference, row in current.items()}
                return get_blocks(list(paths), skipped, literal=True,
                                  expected_sources=paths, expected_records=expected)
        except (OSError, ValueError, TypeError, RecursionError) as error:
            print("ERROR: Could not read catalog records: " + str(error))
            if skipped is not None:
                skipped.append(str(source_inventory.catalog_path))
            return {}
    projects = get_blocks(json_files_regex_list, skipped)

    return projects


def check_block(block: blocks.CodeBlock, json_file: str) -> bool:
    has_error = check_code_block.check_block(
        block, json_file, verbose, all_diagnostics, max_columns,
        force_checks)

    return has_error


def check_projects(build_dir: str, projects_list_file: str | None = None) -> bool:
    """Check active discovered blocks and return whether the run had an error.

    Args:
        build_dir (str): Directory containing extracted examples.
        projects_list_file (str, optional): Selection passed to
            [get_projects()](check_projects.py), or None for a directory scan.

    Returns:
        bool: True if discovery reports invalid state or skipped records, an
        active block check fails, a handled check/recording exception occurs,
        or the final selection refresh fails. False otherwise, including when
        no active blocks are found. [check_code_block.check_block()](check_code_block.py)
        performs each active block's checks.

    Note:
        The function reports OSError, ValueError, and TypeError while checking
        a block or recording its inventory summary, then attempts later blocks.
        After each attempt it restores the entry working directory and resets
        selected-tool links. Cleanup failures and other exceptions propagate;
        discovery errors can also propagate before directory restoration.

        After all checks, a nonempty selection with sources and records is
        refreshed from inventory and written only if discovery reported no
        skipped paths and no per-block exception was handled. A failed checking
        status alone does not prevent this refresh. Empty or older unenriched
        selections are not refreshed. The same three exception types during
        refresh or writing are reported and make the result True. That write
        is separate from inventory updates and can leave a partial selection.
        The entry working directory is restored on normal return.
    """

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
    inventory_error = False

    for project in projects:

        if verbose:
            print(fmt_utils.header("Checking project {}".format(project)))
            print("Number of code blocks: {}".format(len(projects[project])))

        for block, json_file in projects[project]:

            if not block.active:
                continue

            os.chdir(work_dir)  # change to work directory using absolute path

            try:
                has_error = check_block(block, json_file)
            except (OSError, ValueError, TypeError) as error:
                fmt_utils.error(json_file, str(error))
                inventory_error = True
                has_error = True
            finally:
                os.chdir(work_dir)
                toolchain_setup.reset_toolchain()

            if has_error:
                check_error = True

        os.chdir(work_dir)

    os.chdir(work_dir)
    if projects_list_file is not None and not skipped and not inventory_error:
        selection_path = Path(projects_list_file)
        if not selection_path.is_absolute():
            selection_path = Path(build_dir).resolve() / selection_path
        try:
            selection = extract_projects.ProjectsList.from_json_file(str(selection_path))
            if (selection is not None and selection.sources is not None and
                    selection.records is not None and any(selection.records.values())):
                selection.refresh_inventory(str(Path(build_dir).resolve()))
                selection.to_json_file(str(selection_path))
        except (OSError, ValueError, TypeError) as error:
            fmt_utils.error(str(selection_path), str(error))
            check_error = True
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

