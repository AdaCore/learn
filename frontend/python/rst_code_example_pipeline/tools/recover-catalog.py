#!/usr/bin/env python3
"""Recover an interrupted catalog transaction and regenerate its exports."""

import argparse
from contextlib import closing
from pathlib import Path
import sqlite3

from rst_code_example_pipeline.catalog import BUSY_TIMEOUT, STATE_DIRECTORY, Catalog


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--build-dir", "-B", required=True, type=Path,
                        help="Build directory containing the existing catalog")
    args = parser.parse_args()

    try:
        build_dir = args.build_dir.resolve()
        database = (build_dir / STATE_DIRECTORY / "catalog.sqlite3").resolve(strict=True)
        if not database.is_relative_to(build_dir):
            raise ValueError("Catalog path is outside the build directory")

        with closing(sqlite3.connect(database.as_uri() + "?mode=rw", uri=True,
                                     timeout=BUSY_TIMEOUT)) as connection:
            integrity = connection.execute("PRAGMA integrity_check").fetchall()
        if integrity != [("ok",)]:
            raise ValueError(f"integrity_check returned {integrity!r}")

        Catalog(build_dir).regenerate_exports()
    except (OSError, RuntimeError, TypeError, ValueError, sqlite3.Error) as error:
        parser.exit(1, f"Catalog recovery failed: {error}\n")


if __name__ == "__main__":
    main()
