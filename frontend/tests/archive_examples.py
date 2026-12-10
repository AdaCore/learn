"""Create the downloadable source archive for the published chapters in a build."""

import argparse
from contextlib import nullcontext
import os
from pathlib import Path
from tempfile import TemporaryDirectory
from zipfile import ZIP_DEFLATED, ZipFile

from rst_code_example_pipeline import constants, execution, inventory
from rst_code_example_pipeline.catalog import Catalog


def add_example(archive, root, reference, record):
    """Include the selected public directory and its source and project files."""
    metadata = root / reference
    if metadata.resolve() != metadata or not metadata.is_relative_to(root / "projects"):
        raise ValueError(f"Invalid example location: {metadata}")
    if inventory.digest(metadata.read_bytes()) != record["metadata_hash"]:
        raise ValueError(f"Example metadata changed since extraction: {metadata}")
    for name in record["files"]:
        if not (metadata.parent / name).is_file() or (metadata.parent / name).is_symlink():
            raise ValueError(f"Missing example input: {metadata.parent / name}")

    for directory, subdirs, files in os.walk(metadata.parent):
        where = Path(directory)
        subdirs[:] = sorted(name for name in subdirs
                            if name not in {".rst_pipeline", "gnatprove"}
                            and not name.startswith("latest") and not (where / name).is_symlink())
        archive.write(where, where.relative_to(root))
        for name in sorted(files):
            path = where / name
            if (path.is_symlink() or name.endswith(".log") or
                    name == constants.BLOCK_CHECKS_FILENAME or
                    name.startswith("extracted_projects") and name.endswith(".json")):
                continue
            archive.write(path, path.relative_to(root))


def package(build, output, sources):
    root = build.resolve()
    visible = sorted({str(source.resolve()) for source in sources})
    output.parent.mkdir(parents=True, exist_ok=True)
    with execution.extract_build(root) if visible else nullcontext():
        entries = Catalog(root).sources(visible)[0] if visible else {}
        with TemporaryDirectory(dir=output.parent) as temporary_dir:
            temporary = Path(temporary_dir) / "sources.zip"
            count = 0
            with ZipFile(temporary, "w", ZIP_DEFLATED, compresslevel=9) as archive:
                for source in visible:
                    entry = entries.get(source)
                    if entry is None or not entry["complete"]:
                        raise ValueError(f"Published source needs a complete extraction: {source}")
                    for reference, record in sorted(entry["records"].items()):
                        if record["block"]["active"]:
                            add_example(archive, root, reference, record)
                            count += 1
            temporary.replace(output)
    print(f"Archived {count} examples from {len(visible)} published sources in {output}.")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("build", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("sources", type=Path, nargs="*")
    args = parser.parse_args()
    try:
        package(args.build, args.output, args.sources)
    except (OSError, ValueError) as error:
        parser.exit(1, f"Source archive: {error}\n")
