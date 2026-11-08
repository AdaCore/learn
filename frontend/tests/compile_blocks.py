#! /usr/bin/env python3

"""
This program will extract every Ada code block in an Ada source file, and try
to compile and execute them.
The default behavior is to:
- Split the block with ``gnatchop``
- If the user indicated that the example should be ran (more on that later):
   a. Run gnatmake on the unit named 'main' if there are several, or on the
      first and only one if there is only one
   b. Run the resulting program and check the return code
- Else:
   a. Run gcc on every Ada file
Users can annotate their code blocks so that some behavior is adopted, using
the ``:class:`` option for code blocks. The interest is that this will be
usable in the generated HTML too.
Here are the available classes for annotation:
- ``ada-nocheck``: Specifies that the code block should not be checked at all
- ``nosyntax-check``: Specifies that the syntax of the code block should not
  be checked.
- ``ada-syntax-only``: Specifies that only the syntax of the code block should
  be checked, not the semantics.
- ``ada-expect-compile-error``: Specifies that a compilation error is expected.
- ``ada-run``: Specifies that the code should be ran after it is compiled.
- ``ada-run-expect-failure``: Specifies that the code should be ran, and that a
  runtime error is expected.
"""

import argparse
import os
import shutil
import subprocess
from uuid import uuid4
from datetime import datetime

import rst_code_example_pipeline.fmt_utils as fmt_utils

EXTRACTED_PROJECTS_JSON = "extracted_projects_TIMESTAMP.json"
USE_TIMESTAMP = True

if __name__ == "__main__":
    CALL_SCRIPTS = True
    RUN_PROJECT_EXTRACTION = True
    RUN_PROJECT_CHECK = True

    test_error = False

    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('rst_files', type=str, nargs="+",
                        help="The rst file from which to extract doc")
    parser.add_argument('--build-dir', '-B', type=str, default="build",
                        help='Dir in which to build code')

    parser.add_argument('--verbose', '-v', action='store_true',
                        help='Show more information')

    parser.add_argument('--keep_files', '-k', action='store_true',
                        help='Keep files generated in the test')
    parser.add_argument('--all-diagnostics', '-A', action='store_true')
    parser.add_argument('--code-block-at', type=int, default=0)
    parser.add_argument('--max-columns', type=int, default=0)

    mode = parser.add_mutually_exclusive_group()
    mode.add_argument('--changed-files', nargs='+', metavar='PATH')
    mode.add_argument('--since-commit', metavar='REV')
    parser.add_argument('--force-extraction', action='store_true')

    args = parser.parse_args()
    incremental_mode = args.changed_files is not None or args.since_commit is not None
    if incremental_mode and args.code_block_at:
        parser.error('incremental extraction cannot be combined with --code-block-at')
    preserve_files = args.keep_files or incremental_mode

    # Remove the build dir, but only if the user didn't ask for keeping
    # files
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

    # Remove the build dir, but only if the user didn't ask for a specific
    # subset of code_blocks
    if (os.path.exists(args.build_dir) and not preserve_files):
        shutil.rmtree(args.build_dir)

    if test_error:
        fmt_utils.simple_error("TEST ERROR")
        exit(1)
    elif args.verbose:
        fmt_utils.simple_success("TEST SUCCESS")
