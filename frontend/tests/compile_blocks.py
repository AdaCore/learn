#! /usr/bin/env python3

"""Extract and check documentation code examples using the installed commands.

This repository's wrapper runs extract-code followed by check-code. Block
declarations choose syntax, build, run, and proof checks. Ordinary full runs
remove the build directory before and after work unless --keep_files is
supplied. Incremental modes retain it automatically and use positional files or
directories as source scope. Put scope before --changed-files and its path
list, or use --since-commit to compare a Git commit with the current working
tree. Present sources discovered in scope are also refreshed when their saved
baseline is missing, incomplete, or incompatible, even if no change hint names
them.

Each run passes a distinct selection filename to extraction. If extraction
creates that file, the wrapper checks only the records listed in it.
Successfully emitted records can still be checked after handled extraction
errors. If extraction creates no selection file, the wrapper skips checking.
Either subprocess failing makes the wrapper exit with status 1. Incremental
modes cannot be combined with --code-block-at. --force-extraction refreshes
every present source discovered in scope and splits its blocks again. Argument
lists preserve paths containing spaces.

--jobs or -j supplies a positive checking worker count, defaulting to 1. The
wrapper forwards it to check-code after extraction. Parallel checking buffers
each example's standard output and error separately and reports results in
project/record order, rather than completion order.
"""

import argparse
import os
import shutil
import subprocess
from uuid import uuid4
from datetime import datetime

import rst_code_example_pipeline.fmt_utils as fmt_utils
from rst_code_example_pipeline.workers import positive_jobs

EXTRACTED_PROJECTS_JSON = "extracted_projects_TIMESTAMP.json"
USE_TIMESTAMP = True

if __name__ == "__main__":
    CALL_SCRIPTS = True
    RUN_PROJECT_EXTRACTION = True
    RUN_PROJECT_CHECK = True

    test_error = False

    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('rst_files', type=str, nargs="+",
                        help="Source files; incremental modes also accept directory scope")
    parser.add_argument('--build-dir', '-B', type=str, default="build",
                        help='Dir in which to build code')

    parser.add_argument('--verbose', '-v', action='store_true',
                        help='Show more information')

    parser.add_argument('--keep_files', '-k', action='store_true',
                        help='Keep generated files; incremental modes always retain them')
    parser.add_argument('--all-diagnostics', '-A', action='store_true')
    parser.add_argument('--code-block-at', type=int, default=0)
    parser.add_argument('--max-columns', type=int, default=0)
    parser.add_argument('--jobs', '-j', type=positive_jobs, default=1,
                        help='Positive checking worker count; default: 1')

    mode = parser.add_mutually_exclusive_group()
    mode.add_argument('--changed-files', nargs='+', metavar='PATH',
                      help='Changed paths inside scope; place source scope before this option')
    mode.add_argument('--since-commit', metavar='REV',
                      help='Select scoped Git changes from REV to the current working tree')
    parser.add_argument('--force-extraction', action='store_true',
                        help='Split sources again; incremental modes refresh every present source discovered in scope')

    args = parser.parse_args()
    incremental_mode = args.changed_files is not None or args.since_commit is not None
    if incremental_mode and args.code_block_at:
        parser.error('incremental extraction cannot be combined with --code-block-at')
    preserve_files = args.keep_files or incremental_mode

    # Full runs start clean unless retention was requested. Incremental runs
    # keep their persistent baseline and previously generated output.
    if (os.path.exists(args.build_dir) and not preserve_files):
        shutil.rmtree(args.build_dir)

    if USE_TIMESTAMP:
        extracted_projects_json = \
            os.path.abspath(args.build_dir) + "/" + \
            EXTRACTED_PROJECTS_JSON.replace("TIMESTAMP",
                                            datetime.now().strftime("%Y%m%d_%H%M%S") + "_" + uuid4().hex)
    else:
        extracted_projects_json = \
            os.path.abspath(args.build_dir) + "/" + \
            EXTRACTED_PROJECTS_JSON.replace("TIMESTAMP", uuid4().hex)

    if args.verbose:
        print("Storing list of project in " + extracted_projects_json)

    if CALL_SCRIPTS:
        if RUN_PROJECT_EXTRACTION:
            cmd_extract_projects = [
                "extract-code", "--build-dir", os.path.abspath(args.build_dir),
                "--extracted_projects", extracted_projects_json]
            if args.verbose:
                cmd_extract_projects.append("--verbose")
            if args.all_diagnostics:
                cmd_extract_projects.append("--all-diagnostics")
            if args.code_block_at:
                cmd_extract_projects.extend(["--code-block-at", str(args.code_block_at)])
            if args.max_columns:
                cmd_extract_projects.extend(["--max-columns", str(args.max_columns)])
            if args.force_extraction:
                cmd_extract_projects.append("--force-extraction")
            cmd_extract_projects.extend(args.rst_files)
            if args.changed_files is not None:
                cmd_extract_projects.extend(["--changed-files", *args.changed_files])
            elif args.since_commit is not None:
                cmd_extract_projects.extend(["--since-commit", args.since_commit])
            try:
                ret_value = subprocess.run(cmd_extract_projects).returncode
            except OSError as error:
                fmt_utils.error("extract-code", str(error))
                ret_value = 1
            test_error = ret_value != 0

        if RUN_PROJECT_CHECK and os.path.isfile(extracted_projects_json):
            cmd_check_projects = ["check-code", "--extracted_projects",
                                  extracted_projects_json]
            if args.jobs != 1:
                cmd_check_projects.extend(["--jobs", str(args.jobs)])
            if args.verbose:
                cmd_check_projects.append("--verbose")
            if args.all_diagnostics:
                cmd_check_projects.append("--all-diagnostics")
            if args.max_columns:
                cmd_check_projects.extend(["--max-columns", str(args.max_columns)])
            try:
                ret_value = subprocess.run(cmd_check_projects).returncode
            except OSError as error:
                fmt_utils.error("check-code", str(error))
                ret_value = 1
            test_error = test_error or ret_value != 0

    else:
        # NOT IMPLEMENTED!
        exit(1)

    # Incremental runs and explicit retention keep output after checking too.
    if (os.path.exists(args.build_dir) and not preserve_files):
        shutil.rmtree(args.build_dir)

    if test_error:
        fmt_utils.simple_error("TEST ERROR")
        exit(1)
    elif args.verbose:
        fmt_utils.simple_success("TEST SUCCESS")
