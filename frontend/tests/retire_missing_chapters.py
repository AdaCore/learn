"""Retire saved examples whose source disappeared from a full course build."""

import argparse
from pathlib import Path

from rst_code_example_pipeline import execution, inventory


def missing(path):
    try:
        path.lstat()
    except FileNotFoundError:
        return True
    return False


def retire(build, courses, chapter_dirs, *, all_courses, hidden_contents):
    courses = courses.resolve(strict=True)
    selected = set()
    for directory in chapter_dirs:
        if directory.name not in {"chapters", "parts"} or directory.parent.parent.resolve() != courses:
            raise ValueError(f"--chapter-dir must name COURSE/chapters or COURSE/parts "
                             f"under {courses}: {directory}")
        # A manual cleanup can name a directory that disappeared in a rename.
        # An all-course build supplies the current chapter directories.
        if not directory.is_dir() and (all_courses or not missing(directory)):
            raise ValueError(f"--chapter-dir is not a directory: {directory}")
        selected.add(directory.resolve(strict=all_courses))
    if missing(build):
        return
    # Anchor visibility globs at the content root, including directory entries.
    excluded = []
    if hidden_contents is not None and not missing(hidden_contents):
        excluded = ["/" + name.rstrip("/") for name in hidden_contents.read_text().split()]

    with execution.extract_build(build):
        store = inventory.Inventory(build, source_names=[])
        store.adopt_legacy()
        for name in store.source_names():
            path = Path(name)
            if not path.is_relative_to(courses) or path.suffix != ".rst":
                continue
            parts = path.relative_to(courses).parts
            if not ((len(parts) == 3 and parts[1] == "chapters") or
                    (len(parts) == 4 and parts[1] == "parts")):
                continue
            if any(part.startswith(".") for part in parts[2:]):
                continue
            course = courses / parts[0]
            if course / parts[1] not in selected:
                if not all_courses or not missing(course):
                    continue
            if not missing(path) or path.resolve() != path:
                continue
            relative = Path("/") / path.relative_to(courses.parent)
            if any(parent.match(pattern) for pattern in excluded for parent in (relative, *relative.parents)):
                continue
            inventory.Inventory(build, source_names=[name]).remove_source(name)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__, allow_abbrev=False,
                                     epilog="Run from the repository root to use the default paths.")
    parser.add_argument("--chapter-dir", dest="chapter_dirs", metavar="DIR", type=Path,
                        action="append", required=True,
                        help="Clean missing chapters under COURSE/chapters or COURSE/parts. "
                             "The directory may be absent after a rename. Repeat for multiple courses.")
    parser.add_argument("--build-dir", "-B", metavar="DIR", type=Path,
                        default=Path("frontend/dist/test_output"),
                        help="Retained example build directory (default: %(default)s).")
    parser.add_argument("--courses-dir", metavar="DIR", type=Path, default=Path("content/courses"),
                        help="Root containing the course directories (default: %(default)s).")
    parser.add_argument("--all-courses", action="store_true",
                        help="Also clean up vanished course directories. Supply --chapter-dir "
                             "for every current course. Those directories must exist.")
    visibility = parser.add_mutually_exclusive_group()
    visibility.add_argument("--hidden-contents", metavar="FILE", type=Path,
                            help="Read chapter exclusions from FILE (default: hidden_contents.txt "
                                 "in the parent of the courses directory).")
    visibility.add_argument("--include-hidden", action="store_true",
                            help="Ignore chapter exclusions when cleaning missing entries.")
    args = parser.parse_args()
    hidden_contents = args.hidden_contents or args.courses_dir.parent / "hidden_contents.txt"
    try:
        retire(args.build_dir, args.courses_dir, args.chapter_dirs, all_courses=args.all_courses,
               hidden_contents=None if args.include_hidden else hidden_contents)
    except (OSError, ValueError, RuntimeError) as error:
        parser.exit(1, f"Chapter cleanup: {error}\n")
