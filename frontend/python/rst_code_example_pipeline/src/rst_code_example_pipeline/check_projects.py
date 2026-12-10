#! /usr/bin/env python3

"""Check extracted examples selected from a build directory.

The check-code command uses check_projects() to find saved block descriptions
and run their requested checks. An existing SQLite catalog identifies the
current records for each source document.

Without one, the command can import legacy inventory and readable older block
records before checking. Previously unknown sources inferred from those records
get incomplete entries; invalid older metadata is recorded as a discovery
error. Import creates a catalog only if at least one current record or
discovery error exists. An explicit empty record selection skips this import,
checks nothing, and creates no catalog.

A selection with record paths limits discovery to those exact paths; otherwise
project names or all current catalog records determine the scope. Before a
catalog exists, directory scanning remains the fallback. Catalog errors are
reported without a fallback scan.

The command rejects outside-root paths and checks selected source names.
Enriched selections also require the actual metadata bytes to match their saved
digest. Inactive blocks are skipped.

check_block() uses CheckSession to load and save full checking results; the
catalog commits a result and summary together before exporting JSON. Discovery
errors, publication failures, and failed checks make the command fail;
unhandled errors can also terminate it.

After checking, the command refreshes a nonempty enriched selection from
inventory if discovery reported no skipped paths and no per-block exception was
handled. Reused results keep their original checking times.

Use --jobs or -j with a positive integer to check independent examples in
separate spawned Python processes; the default 1 checks inline. The command
deduplicates resolved metadata paths and orders work by project and path. It
buffers each parallel task's standard output and error separately, then prints
results in work order. Worker failures and unavailable results make the command
fail and suppress selection refresh. If the parent is interrupted, pool
shutdown can wait for running tasks; completed results remain saved.
The parent refreshes the build directory's inventory JSON after the workers
finish, including when some checks fail.
"""

import argparse
import os
import glob
from collections import Counter
from concurrent.futures import Future, ProcessPoolExecutor
import multiprocessing
import sys
from pathlib import Path

from . import blocks
from . import catalog
from . import chapter_checks
from . import check_code_block
from . import constants
from . import extract_projects
from . import fmt_utils
from . import identities
from . import inventory
from . import workers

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
            mapped to source-inventory rows. Each must supply metadata_hash,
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
                    matches = inventory.digest(Path(json_file_path).read_bytes()) == expected["metadata_hash"]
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
                 skipped: list[str] | None = None,
                 selected_sources: set[str] | None = None) -> dict[str, list[tuple[blocks.CodeBlock, str]]]:
    """Find saved block descriptions after changing into the build directory.

    Args:
        build_dir (str): Directory containing extracted examples and optional [catalog
            and inventory state](inventory.py).
        projects_list_file (str, optional): [ProjectsList](extract_projects.py)
            selection. Relative paths are interpreted from build_dir. None selects all
            current catalog records, or scans if no catalog exists.
        skipped (list[str], optional): List receiving paths for invalid state, invalid
            selections, initial-discovery errors, and records skipped by
            [get_blocks()](check_projects.py). Reports are printed even without it.
        selected_sources (set, optional): Receives the names in an exact record
            selection, including documents with zero examples.

    Returns:
        dict: Project names mapped to lists of (CodeBlock, absolute record path) pairs.
        Valid records can be returned alongside reported errors.

    A records selection supplies literal paths resolved inside build_dir, with
    repeated resolved paths considered once. Sources must match the selection.
    When the selection includes descriptions in its sources mapping, the
    expected row is looked up under the supplied reference before
    normalization; actual metadata bytes must match its metadata_hash.
    Conflicting source or enriched rows for the same resolved path are
    reported. An empty records mapping returns no blocks without initializing a
    catalog.

    Before loading requested exact paths or searching all records or selected
    projects, the function calls [Inventory.adopt_legacy()](inventory.py). That
    helper creates a missing catalog only if at least one current legacy record
    or discovery error exists. An explicit empty records selection skips the
    call. Once a catalog exists, explicit records must be current and belong to
    the selected source. A project-only selection queries current records below
    those projects; no selection queries all current records. These latter two
    routes also compare actual metadata with catalog digests and report stored
    discovery errors. An explicit selection uses its own enriched digests, if
    any; [CheckSession](inventory.py) separately verifies catalog metadata for
    checks that are not skipped by a no-check declaration. If no catalog was
    established, project/all discovery uses directory scanning.

    Note:
        The function first constructs Inventory with an empty source scope, checking
        core state paths and catalog schema without loading every source payload. Legacy
        inventory JSON, when used, is still validated in full. Missing state is valid.
        The function reports OSError, ValueError, TypeError, and RecursionError from
        handled state, selection, and catalog operations and returns no records for
        those failures. It never substitutes a directory scan after a catalog error. A
        missing or nonregular explicit selection is an error. Other failures, including
        missing expected mapping keys, can propagate. Normal return leaves cwd at build_dir. Discovery prepares no tool environment.

        The optional source-checkout [selection
        explanation](../../ARCHITECTURE.md#selecting-records-for-checking)
        describes the formats and discovery routes.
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

        if extracted_projects.records is not None:
            if selected_sources is not None:
                selected_sources.update(extracted_projects.records)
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
    """Call the public checking API with this module's current options.

    block is a [CodeBlock](blocks.py) and json_file identifies its metadata.
    The function passes this module's verbosity, diagnostics, column limit, and
    force settings to [check_code_block.check_block()](check_code_block.py),
    then returns that API's True-means-error flag. Exceptions propagate.
    [check_projects()](check_projects.py) uses this helper for jobs=1; parallel
    work uses [workers.check_record()](workers.py) with copied options.
    """
    has_error = check_code_block.check_block(
        block, json_file, verbose, all_diagnostics, max_columns,
        force_checks)

    return has_error


def check_projects(build_dir: str, projects_list_file: str | None = None,
                   jobs: int = 1, *, reuse_chapters: bool = False) -> bool:
    """Check active selected blocks and return whether any part of the run failed.

    Args:
        build_dir (str): Root containing extracted examples and optional catalog state.
        projects_list_file (str, optional): Selection passed to
            [get_projects()](check_projects.py). Relative paths use build_dir.
            None selects all current catalog records, with directory scanning
            only before a catalog is established.
        jobs (int): Positive worker count, defaulting to 1. Booleans, nonintegers,
            and values below one raise ValueError before discovery.
        reuse_chapters (bool): Validate complete selected chapters as a group
            before scheduling individual checks. Forced checks bypass this step.

    The function discovers blocks, skips inactive entries, resolves metadata
    paths, and considers each resulting path once. It orders work by project
    and resolved path. jobs=1 calls this module's
    [check_block()](check_projects.py) inline with current options. Larger
    counts use a
    [ProcessPoolExecutor](https://docs.python.org/3/library/concurrent.futures.html#concurrent.futures.ProcessPoolExecutor)
    with the [spawn start
    method](https://docs.python.org/3/library/multiprocessing.html#contexts-and-start-methods),
    passing copied flags, reuse policy, and toolchain configuration to
    [workers.check_record()](workers.py). Python callers must use a safely
    importable main module, normally with an if __name__ == "__main__" entry
    guard.

    Returns:
        bool: True for discovery errors, failed checks, handled checking/publication
        exceptions, unavailable worker results, or failed inventory or selection
        refresh. False otherwise, including when there is no active work. The
        parent inspects every submitted future and emits separately buffered
        stdout and stderr in work order. Their original interleaving can be lost.

    In inline mode the function reports OSError, ValueError, and TypeError from
    a block check and attempts later blocks. In parallel mode it records
    submission errors and reports errors returned or raised by each future.
    When a worker catches Exception, SystemExit, or KeyboardInterrupt, it sets
    CheckResult.storage_error. After pool shutdown the parent attempts to
    refresh inventory JSON from committed catalog results, including when
    workers reported errors. A failed inventory refresh, a worker storage
    error, or a discovery skip prevents the final selection refresh.
    If a check returns a failure result, the function can still refresh a
    nonempty enriched selection with that actual summary.
    Older unenriched and empty selections are not refreshed. Handled
    refresh/write failures make the return value True; the selection write
    remains separate from catalog commits and JSON exports.

    The function restores its entry cwd in a finally clause, including when
    discovery raises. If that restoration fails, its error can replace an
    earlier exception. Discovery, configuration, pool setup or shutdown, and
    unhandled checking errors can propagate. Parent KeyboardInterrupt also
    propagates; pool shutdown may wait for running work. A broken pool can
    leave examples unchecked. Completed publications remain, and external-tool
    termination or rollback of all filesystem changes is not guaranteed. See
    the optional source-checkout [parallel
    explanation](../../ARCHITECTURE.md#checking-independent-examples-in-parallel).
    """

    if type(jobs) is not int or jobs < 1:
        raise ValueError("jobs must be a positive integer")
    work_dir = os.getcwd()
    build_root = Path(build_dir).resolve()
    skipped: list[str] = []
    check_error = inventory_error = False
    chapters = None
    try:
        selected_sources = set() if projects_list_file is not None else None
        projects = get_projects(str(build_root), projects_list_file, skipped, selected_sources)
        check_error = bool(skipped)
        seen: set[str] = set()
        work: list[tuple[str, blocks.CodeBlock, str]] = []
        for project in sorted(projects):
            for block, json_file in sorted(projects[project], key=lambda item: str(Path(item[1]).resolve())):
                if not block.active:
                    continue
                path = str(Path(json_file).resolve())
                if path not in seen:
                    seen.add(path)
                    work.append((project, block, path))
        counts = Counter(project for project, _, _ in work)
        previous_project: str | None = None

        def announce(project: str) -> None:
            nonlocal previous_project
            if verbose and previous_project != project:
                print(fmt_utils.header("Checking project {}".format(project)))
                print("Number of code blocks: {}".format(counts[project]))
            previous_project = project

        os.chdir(work_dir)
        if reuse_chapters and not skipped and not force_checks and check_code_block.LOOK_FOR_PREVIOUS_CHECKS:
            chapters = chapter_checks.ChapterChecks(build_root, max_columns)
            chapters.prepare(work, selected_sources)
        replay = chapters.replays if chapters else {}
        if jobs == 1 or len(replay) == len(work):
            for project, block, json_file in work:
                announce(project)
                try:
                    if json_file in replay:
                        failed = chapter_checks.report_saved(replay[json_file], block, verbose, all_diagnostics)
                    else:
                        failed = check_block(block, json_file)
                    check_error = failed or check_error
                except (OSError, ValueError, TypeError) as error:
                    fmt_utils.error(json_file, str(error))
                    check_error = inventory_error = True
                finally:
                    os.chdir(work_dir)
        elif work:
            options = workers.capture_options(verbose, all_diagnostics, max_columns,
                                              force_checks, check_code_block.LOOK_FOR_PREVIOUS_CHECKS,
                                              defer_inventory_for=build_root)
            futures: dict[str, Future[workers.CheckResult] | BaseException] = {}
            try:
                with ProcessPoolExecutor(max_workers=jobs,
                                         mp_context=multiprocessing.get_context("spawn")) as executor:
                    for project, block, json_file in work:
                        if json_file in replay:
                            continue
                        try:
                            future = executor.submit(workers.check_record, block, json_file, options)
                            futures[json_file] = future
                        except Exception as error:
                            futures[json_file] = error
                    for project, block, json_file in work:
                        announce(project)
                        if json_file in replay:
                            failed = chapter_checks.report_saved(replay[json_file], block, verbose, all_diagnostics)
                            check_error = failed or check_error
                            continue
                        future = futures[json_file]
                        try:
                            if isinstance(future, BaseException):
                                error = future
                            else:
                                error = future.exception()
                            if error is not None:
                                fmt_utils.error(json_file, type(error).__name__ + ": " + str(error))
                                check_error = inventory_error = True
                                continue
                            assert not isinstance(future, BaseException)
                            result = future.result()
                            sys.stdout.write(result.stdout)
                            sys.stderr.write(result.stderr)
                            check_error = result.has_error or check_error
                            inventory_error = result.storage_error or inventory_error
                        except Exception as error:
                            fmt_utils.error(json_file, type(error).__name__ + ": " + str(error))
                            check_error = inventory_error = True
            finally:
                try:
                    catalog.Catalog(build_root).refresh_inventory_export()
                except (OSError, ValueError, TypeError) as error:
                    fmt_utils.error(str(build_root), "Could not refresh inventory JSON: " + str(error))
                    check_error = inventory_error = True
        if chapters is not None and not inventory_error:
            chapters.finish()
            if chapters.has_error:
                check_error = inventory_error = True
        if projects_list_file is not None and not skipped and not inventory_error:
            selection_path = Path(projects_list_file)
            if not selection_path.is_absolute():
                selection_path = build_root / selection_path
            try:
                selection = extract_projects.ProjectsList.from_json_file(str(selection_path))
                if (selection is not None and selection.sources is not None and
                        selection.records is not None and any(selection.records.values())):
                    selection.refresh_inventory(str(build_root))
                    selection.to_json_file(str(selection_path))
            except (OSError, ValueError, TypeError) as error:
                fmt_utils.error(str(selection_path), str(error))
                check_error = True
        return check_error
    finally:
        if chapters is not None:
            chapters.resources.close()
        os.chdir(work_dir)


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
    parser.add_argument('--jobs', '-j', type=workers.positive_jobs, default=1,
                        help='Positive block worker count; 1 checks inline (default: 1)')
    parser.add_argument('--reuse-chapters', action='store_true',
                        help='Reuse and record complete chapter checks in the build catalog')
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

    test_error = check_projects(build_dir, extracted_projects, jobs=args.jobs, reuse_chapters=args.reuse_chapters)

    if test_error:
        fmt_utils.simple_error("TEST ERROR")
        exit(1)
    elif verbose:
        fmt_utils.simple_success("TEST SUCCESS")

