"""Run the public multi-project checker with one copied tool configuration."""

import json
import sys

from rst_code_example_pipeline import check_projects, check_code_block, toolchain_info


def main():
    build, raw_configuration, jobs, raw_options = sys.argv[1:]
    configuration = json.loads(raw_configuration)
    options = json.loads(raw_options)
    toolchain_info.TOOLCHAIN_PATH.clear()
    toolchain_info.TOOLCHAIN_PATH.update(configuration["paths"])
    toolchain_info.DEFAULT_VERSION.clear()
    toolchain_info.DEFAULT_VERSION.update(configuration["defaults"])
    toolchain_info.TOOLCHAINS.clear()
    toolchain_info.TOOLCHAINS.update(configuration["versions"])
    check_projects.verbose = options.get("verbose", True)
    check_projects.all_diagnostics = options.get("all_diagnostics", False)
    check_projects.max_columns = options.get("max_columns", 0)
    check_projects.force_checks = options.get("force", False)
    check_code_block.LOOK_FOR_PREVIOUS_CHECKS = options.get("reuse", True)

    failed = check_projects.check_projects(
        build, options.get("selection"), jobs=int(jobs)
    )
    raise SystemExit(int(failed))


if __name__ == "__main__":
    main()
