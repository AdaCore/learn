#! /usr/bin/env python3

"""Extract Ada and C examples from reStructuredText documents for checking.

The extract-code command calls analyze_file() for each document. Every code
block must name a project. The function splits examples into source files,
using gnatchop for Ada or filename markers for manual splitting, and
accumulates those files separately for each project within one document. Each
emitted block gets its own snapshot of the sources available at that point and
a block_info.json record describing its requested checks. The function
generates project files for requested builds and Ada proofs.

The command can write a JSON selection of its emitted record paths for
check-code. Targeted extraction prepares the full selected project to determine
its current example references (`accumulated_text_hash_short`) before emitting
selected examples. Earlier references absent from that set are obsolete,
regardless of edits or block insertions.

The function reports handled extraction and declaration errors and attempts
later blocks. The command also attempts later input files after handled input
or selection errors. Any extraction failure makes the command exit
unsuccessfully; a block without a project name stops extraction immediately.

The command can reuse a block's previously split source contents from the
build directory's extraction cache. Those contents still populate the current
accumulated sources. Forced extraction splits again, while the checking
commands separately control reuse of their saved results.

The command also records which source document produced each saved block in a
SQLite catalog, separate from its current selection. Inventory loads only this
document's source entry and saves its changes with concurrent-change checks.
The inventory marks a source complete when full extraction succeeds, including
when the document contains no supported blocks. Targeted or failed extraction
leaves it incomplete. The catalog commits before inventory JSON is exported
and a selection is written. Storage, conflict, and export failures make
extraction fail, without undoing earlier occurrence writes or all directory
cleanup.

Incremental modes use positional source files or directories as scope. The
command refreshes present documents explicitly named as changed or identified
as changed since a Git commit. It also refreshes other present sources
discovered within scope when their retained baseline is missing, incomplete,
or incompatible. Compatible unchanged documents stay in place. Removed sources
are cleaned up without entering the new checking selection. Put scope before
--changed-files and its paths. Incremental modes cannot be combined with
--code-block-at; --force-extraction refreshes every present source discovered
in scope.
"""

# The text above is what argparse prints as this command's help
# description. It is deliberately free of ReST markup and of any layout
# worth preserving: the default help formatter re-wraps a description into a
# single filled paragraph, so a list would arrive as a run-on sentence and
# inline literals would arrive with their backquotes intact.

from __future__ import annotations

import hashlib
import copy
import os
import re
import shutil
import json
from collections.abc import Iterator
from contextlib import contextmanager, nullcontext
from pathlib import Path
import tempfile

from .chop import manual_chop, real_gnatchop
from .resource import Resource

from . import blocks
from . import constants
from . import extraction_cache
from . import execution
from . import fmt_utils
from . import identities
from . import incremental
from . import inventory
from . import toolchain_setup


current_config = blocks.ConfigBlock(
    run_button=False, prove_button=True, accumulate_code=False
)


class Diag(object):
    def __init__(self,
                 file: str,
                 line: int,
                 col: int,
                 msg: str) -> None:
        self.file: str = file
        self.line: int = line
        self.col: int = col
        self.msg: str = msg

    def __repr__(self) -> str:
        return "{}:{}:{}: {}".format(self.file, self.line, self.col, self.msg)


verbose: bool = False
code_block_at: int | None = None
force_extraction: bool = False

BASE_PROJECT_DIR = "projects"

def get_project_dir(project: str) -> str:
    return BASE_PROJECT_DIR + "/" + project.replace(".", "/")


COMMON_ADC = """
--  pragma Restrictions (No_Specification_of_Aspect => Import);
--  pragma Restrictions (No_Use_Of_Pragma => Import);
--  pragma Restrictions (No_Use_Of_Pragma => Interface);
--  pragma Restrictions (No_Use_Of_Pragma => Linker_Options);
--  pragma Restrictions (No_Dependence => System.Machine_Code);
--  pragma Restrictions (No_Dependence => Machine_Code);
"""

SPARK_ADC = """
pragma Profile(GNAT_Extended_Ravenscar);
pragma Partition_Elaboration_Policy(Sequential);
pragma SPARK_Mode (On);
pragma Warnings (Off, "no Global contract available");
pragma Warnings (Off, "subprogram * has no effect");
pragma Warnings (Off, "file name does not match");
"""

MAIN_GPR="""
project Main is

   --MAIN_PLACEHOLDER--

   package Compiler is
      for Default_Switches ("Ada") use ("-g", "-O0");
      --COMPILER_SWITCHES_PLACEHOLDER--
   end Compiler;

   package Builder is
      for Default_Switches ("Ada") use ("-g");
      for Global_Configuration_Pragmas use "{}";
   end Builder;

end Main;
""".format(constants.PROJECT_PRAGMAS_FILENAME)

MAIN_SPARK_GPR="""
project Main_Spark is

   --MAIN_PLACEHOLDER--

   package Compiler is
      for Default_Switches ("Ada") use ("-g", "-O0");
      --COMPILER_SWITCHES_PLACEHOLDER--
   end Compiler;

   package Builder is
      for Default_Switches ("Ada") use ("-g");
      for Global_Configuration_Pragmas use "{}";
   end Builder;

end Main_Spark;
""".format(constants.SPARK_PROJECT_PRAGMAS_FILENAME)

def write_project_file(main_file: str | None,
                       compiler_switches: list[str],
                       spark_mode: bool) -> str:
    """Writes the project file for a code block, and its pragmas file

    Both files are written into the current working directory, which the
    caller has already changed to the block's own directory.

    Args:
        main_file (str, optional): The source file holding the main
            procedure, or None to generate a project that names no main.
        compiler_switches (list[str]): Switches added to the ``Compiler``
            package of the generated project.
        spark_mode (bool): Selects the SPARK variants of the project file
            and of the configuration pragmas file.

    Returns:
        str: The name of the project file that was written.

    Note:
        The project gets a ``for Main use`` attribute only when a main file
        is passed, and the caller passes one only for a code block that is
        meant to be run. That restriction is deliberate rather than
        incidental: a code block that is only compiled may legitimately have
        no main procedure at all -- a package spec and body on their own are
        a complete example -- and naming a main for such a block would send
        the builder looking for something to link that the block does not
        contain. The extraction tests pin both halves of the distinction:
        the attribute is present for a runnable code block and absent
        otherwise.
    """
    gpr_filename = constants.PROJECT_FILENAME
    adc_filename = constants.PROJECT_PRAGMAS_FILENAME
    main_gpr = MAIN_GPR

    if spark_mode:
        gpr_filename = constants.SPARK_PROJECT_FILENAME
        adc_filename = constants.SPARK_PROJECT_PRAGMAS_FILENAME
        main_gpr = MAIN_SPARK_GPR

    adc_content = COMMON_ADC
    if spark_mode:
        adc_content += '\n' + SPARK_ADC

    with open(gpr_filename, u"w") as gpr_file:

        filtered_switches = []
        for switch in compiler_switches:
            filtered_switches.append('"' + switch + '"')
        if filtered_switches:
            placeholder_str = "--COMPILER_SWITCHES_PLACEHOLDER--"
            switches_str = ', '.join(filtered_switches)
            line_str = f'for Switches ("Ada") use ({switches_str});'
            main_gpr = main_gpr.replace(placeholder_str, line_str)

        if main_file is not None:
            mains = [main_file]
            main_list = [f'"{x}"' for x in mains]
            to_insert = f"for Main use ({', '.join(main_list)});"
        else:
            to_insert = f""
        main_gpr = main_gpr.replace("--MAIN_PLACEHOLDER--", to_insert)

        gpr_file.write(main_gpr)

    with open(adc_filename, u"w") as adc_file:
        adc_file.write(adc_content)

    return gpr_filename

class ProjectsList(object):
    """Represent the extracted block records selected for a checking run.

    The [extract-code command](../../README.md#save-a-selection-from-extraction) writes
    this object as JSON, and [check_projects.get_projects()](check_projects.py) reads it
    to find records to check. The ``projects`` mapping names projects; the optional
    ``records`` mapping supplies exact block-info paths grouped under normalized source
    filenames. Record paths are relative to the build directory, even when the selection
    file is stored elsewhere.

    The optional ``sources`` mapping describes the same selected records with input-byte
    identities, extraction completeness, saved block information, and checking summaries
    supplied by [inventory.Inventory](inventory.py). It is a subset for this selection,
    separate from the persistent inventory of all processed documents in the
    [Catalog](catalog.py). Neither this JSON selection nor the exported inventory.json
    overrides an existing catalog.

    With records=None, checking uses project names to query current catalog records in
    those project subtrees. It scans project directories only if no catalog is
    established. An empty records mapping explicitly selects no records. For an optional
    source-checkout explanation, see [record
    selection](../../ARCHITECTURE.md#selecting-records-for-checking).
    """

    @staticmethod
    def from_json_file(json_filename: str) -> ProjectsList | None:
        """Read a selection file and return a ProjectsList object, or None.

        json_filename names the file; relative paths use the current working directory.
        None is returned when it does not name a regular file. When records is omitted,
        checking uses project names to query an existing catalog, with directory
        scanning only as a fallback before a catalog exists. File-reading and
        JSON-decoding errors propagate, as do constructor errors while validating
        projects, records, and optional source descriptions. This method neither reads
        the selected output files nor refreshes the inventory.
        """

        if os.path.isfile(json_filename):
            with open(json_filename, u'r') as f:
                projects_info = json.load(f)
                return ProjectsList(**projects_info)

        return None

    def __init__(self, projects: dict[str, bool] | None = None,
                 records: dict[str, list[str]] | None = None,
                 sources: dict[str, object] | None = None) -> None:
        """Create a selection from project names and optional exact record paths.

        Args:
            projects (dict[str, bool], optional): Project names mapped to Boolean
                values. None creates an empty mapping. Checking uses the names to select
                current catalog records below those projects, or to scan directories
                before a catalog exists. Producers use True.
            records (dict[str, list[str]], optional): Source filenames mapped to lists
                of selected block-info paths. None selects projects as described above;
                an empty mapping selects nothing. Producers normalize source names with
                [identities.source_path()](identities.py) and make paths relative to the
                build directory.
            sources (dict[str, object], optional): Source descriptions accepted by
                [inventory.validate_sources()](inventory.py). They must have the same
                source keys and per-source record-path sets as records. None creates a
                selection without those descriptions.

        Raises:
            ValueError: If projects is not a string-to-Boolean dictionary, records is
            not a string-to-list-of-strings dictionary, or sources does not match
            records. The source validator can also raise errors for invalid fields or
            object construction and serialization failures. Construction reads no block
            files and does not resolve selected paths against a build directory.
        """
        self.projects: dict[str, bool] = projects if projects is not None else \
            dict()
        if records is not None and (
                not isinstance(records, dict) or
                any(not isinstance(source, str) or not isinstance(paths, list) or
                    any(not isinstance(path, str) for path in paths)
                    for source, paths in records.items())):
            raise ValueError("Invalid extracted record selection")
        if (not isinstance(self.projects, dict) or
                any(not isinstance(name, str) or type(value) is not bool
                    for name, value in self.projects.items())):
            raise ValueError("Invalid extracted project mapping")
        self.records = records
        self.sources = inventory.validate_sources(sources) if sources is not None else None
        if self.sources is not None and (
                self.records is None or set(self.sources) != set(self.records) or
                any(set(entry["records"]) != set(self.records[source])
                    for source, entry in self.sources.items())):
            raise ValueError("Source inventory does not match record selection")

    def to_json_file(self, json_filename: str) -> None:
        """Write projects and the non-None records and sources fields as JSON.

        When records is omitted, checking uses project names for catalog subtree
        queries, with directory scanning only before a catalog exists. An empty mapping
        explicitly selects no blocks. The caller supplies json_filename, whose relative
        path uses the current working directory. This method does not refresh or
        revalidate the object, create parent directories, or update the persistent
        inventory. The method writes directly to the selection file. File or
        serialization errors propagate and can leave a partial file.
        """
        projects_info: dict[str, object] = {"projects": self.projects}
        if self.records is not None:
            projects_info["records"] = self.records

        if self.sources is not None:
            projects_info["sources"] = self.sources

        with open(json_filename, u'w') as f:
            json.dump(projects_info, f, indent=4)

    def add(self, project: str) -> None:
        self.projects[project] = True

    def replace_records(self, rst_file: str, paths: list[str],
                        build_dir: str) -> None:
        """Replace one source's selected record paths, retaining other source entries.

        Args:
            rst_file (str): Source filename to normalize as the mapping key.
            paths (list[str]): Emitted block-info paths relative to build_dir.
                An empty list records that no block was emitted for this source.
            build_dir (str): Build root used to resolve record paths and load the
                persistent inventory or available extracted output.

        Note:
            If records is None, this function first scans the named projects
            and groups their readable block records by normalized source path.
            It raises ValueError for a record that cannot be loaded or lacks
            a string source filename. File-reading errors can also propagate.
            The in-memory mapping may already be partly changed when adoption
            fails. The method then calls [refresh_inventory()](extract_projects.py) to
            normalize all selected paths and refresh their source descriptions and
            project names. That step can save newly captured older output in the
            persistent inventory. Path, inventory, and output-reading errors can
            propagate after the selection has partly changed. This method does not
            write the selection file; the caller uses [to_json_file()](extract_projects.py)
            to persist it.
        """
        if self.records is None:
            self.records = {}
            for project in self.projects:
                directory = Path(build_dir) / get_project_dir(project)
                for info_path in sorted(directory.rglob(constants.BLOCK_INFO_FILENAME)):
                    block = blocks.CodeBlock.from_json_file(str(info_path))
                    if block is None or not isinstance(block.rst_file, str):
                        raise ValueError("Cannot adopt legacy block record: " +
                                         str(info_path))
                    source = identities.source_path(block.rst_file)
                    record = info_path.relative_to(build_dir).as_posix()
                    records = self.records.setdefault(source, [])
                    if record not in records:
                        records.append(record)
        self.records[identities.source_path(rst_file)] = paths
        self.refresh_inventory(build_dir)

    def refresh_inventory(self, build_dir: str) -> None:
        """Refresh the selected paths, source descriptions, and project names.

        Args:
            build_dir (str): Build root used to resolve records and load
                [inventory.Inventory](inventory.py).

        The method leaves a projects-only selection (records is None) unchanged.
        Otherwise, it normalizes source filenames, resolves each selected path
        inside build_dir, and deduplicates the resulting relative paths. It calls
        [Inventory.selected_sources()](inventory.py) to populate sources, loading only
        source entries named by the normalized selection rather than every catalog
        source. It then rebuilds projects from that subset. Cleanup-only rows are omitted.

        This changes the object without writing its selection file. Capturing
        older output for a source without a persistent entry also saves an
        incomplete inventory entry. If a source already has a persistent entry,
        the method can capture existing output that is not recorded there. The
        captured row is included in the selection without being added to that
        persistent entry.
        A resolved path outside build_dir raises ValueError. Inventory validation,
        metadata reading, file hashing, and persistence errors propagate. The
        object or inventory may already be partly changed when an error occurs.
        """
        if self.records is None:
            return
        root = Path(build_dir).resolve()
        normalized: dict[str, list[str]] = {}
        for source, references in self.records.items():
            paths = normalized.setdefault(identities.source_path(source), [])
            for reference in references:
                path = (root / reference).resolve()
                if not path.is_relative_to(root):
                    raise ValueError("Selected record escapes the build directory: " + reference)
                relative = path.relative_to(root).as_posix()
                if relative not in paths:
                    paths.append(relative)
        self.records = normalized
        self.sources = inventory.Inventory(root, source_names=list(self.records)).selected_sources(self.records)
        self.projects = {project: True for entry in self.sources.values()
                         for project in entry["projects"]}


@contextmanager
def _source_transaction(block: blocks.CodeBlock, project_dir: Path,
                        current_sources: set[str],
                        source_cache: extraction_cache.SourceCache,
                        publish_cache: bool = True) -> Iterator[tuple[list[Resource], dict[str, str]]]:
    """Prepare cumulative sources while the caller saves one occurrence.

    Use this [context
    manager](https://docs.python.org/3/library/contextlib.html#contextlib.contextmanager)
    in a with statement. It backs up the preceding sources and prepares a
    temporary copy, and obtains this block's source contents from source_cache.
    Those contents can be reused or freshly split. The helper writes them into
    the copy and calculates the combined source digests. Before yielding, it
    replaces the project's latest directory. A normal context exit retains the
    new tree.

    Args:
        block (blocks.CodeBlock): [Block description](blocks.py) supplying
            source text, the splitting method, and compiler switches.
        project_dir (Path): Existing project directory containing latest,
            if earlier blocks have supplied sources.
        current_sources (set[str]): Filenames contributed by preceding
            successful blocks. This set is not modified.
        source_cache (extraction_cache.SourceCache): [Source cache](extraction_cache.py)
            for the build root's .rst_pipeline/extraction directory. It supplies
            this block's source contents from a saved record or by calling the
            splitting function. The caller
            does not need to select tools in advance. For compiler-based splitting,
            this helper obtains a temporary [tool environment](toolchain_setup.py)
            and passes it to cache-input probing and gnatchop. Manual splitting
            needs no tool environment.
        publish_cache (bool): Save fresh split contents after successful writes.
            False permits a validation pass to read the cache without changing it.

    Yields:
        tuple[list[Resource], dict[str, str]]: A list of this block's [Resource objects](resource.py),
        each containing an output basename and source text, and a dictionary
        mapping all accumulated filenames to byte-content digests calculated
        by [identities.source_snapshot()](identities.py).

    Raises:
        ValueError: If splitting produces no files or an output filename
            contains directory components.

    Note:
        Preparation errors leave latest untouched. If installing latest or
        executing the with body raises, this helper removes the installed tree,
        restores the backup if one existed, and re-raises. Recovery errors can
        interrupt restoration and replace the original exception. Temporary
        directory cleanup after installation can fail without restoring latest.
        Other splitting, copying, writing, and hashing errors also propagate.
        The helper records the contribution's input information in
        block.extraction. After the with body succeeds, publish_cache=True
        asks source_cache to save fresh contents. Handled cache-save errors produce warnings.
        Saving precedes temporary-directory cleanup and final selection
        writing; those later failures do not undo a cache record already saved.
        The helper does not change the working directory or restore emitted
        occurrence directories. See the optional source-checkout
        [failure explanation](../../ARCHITECTURE.md#handling-extraction-failures).
        For the optional source-checkout explanation of cached source contents,
        see [extraction reuse](../../ARCHITECTURE.md#reusing-source-extraction).
    """
    latest = project_dir / "latest"
    with tempfile.TemporaryDirectory(prefix=".extract-", dir=project_dir) as temporary:
        stage = Path(temporary) / "sources"
        backup = Path(temporary) / "previous"
        if latest.exists():
            shutil.copytree(latest, backup)
            shutil.copytree(backup, stage)
        else:
            stage.mkdir()
        split = block.text.splitlines()
        context = (nullcontext(None) if block.manual_chop else
                   toolchain_setup.environment(block, ("gnatchop",)))
        with context as env:
            contribution = source_cache.prepare(
                block, lambda: (manual_chop(split) if block.manual_chop else
                                real_gnatchop(split, block.compiler_switches, env=env)),
                **({"env": env} if env is not None else {}))
        source_files = contribution.sources
        block.extraction = contribution.provenance
        if not source_files:
            raise ValueError("Failed to chop example, skipping")
        for source in source_files:
            if Path(source.basename).name != source.basename:
                raise ValueError("Source filename must be a basename: " + source.basename)
            with open(stage / source.basename, "w") as source_file:
                source_file.write(source.content)
        names = current_sources | {source.basename for source in source_files}
        snapshot = identities.source_snapshot(stage, names)
        try:
            if latest.exists():
                shutil.rmtree(latest)
            shutil.copytree(stage, latest)
            yield source_files, snapshot
            if publish_cache:
                source_cache.publish(contribution)
        except BaseException:
            if latest.exists():
                shutil.rmtree(latest)
            if backup.exists():
                shutil.copytree(backup, latest)
            raise


@contextmanager
def _complete_example(block: blocks.CodeBlock, project_dir: Path,
                      current_sources: set[str],
                      source_cache: extraction_cache.SourceCache,
                      publish_cache: bool = True) -> Iterator[tuple[list[Resource], Path, set[str], bytes]]:
    """Prepare complete input files and their canonical bytes for one block.

    Use this context manager inside an existing project_dir. It validates the
    requested operations, accumulates sources through [_source_transaction()](extract_projects.py),
    and generates the requested project/configuration files in a temporary
    candidate directory. It sets the block's file descriptions and calculates
    `accumulated_text_hash` and `accumulated_text_hash_short` from the complete
    inputs.
    current_sources names preceding successful contributions and is not changed.
    source_cache supplies split contents; publish_cache=False suppresses cache writes.

    The yielded tuple contains this block's [Resource objects](resource.py), the temporary
    complete-file directory, its filenames, and [canonical input bytes](identities.py).
    The directory exists only inside the with statement. No public example metadata
    or directory is published. Successful exit retains latest accumulated sources;
    errors during preparation or the with body trigger the restoration attempted by
    [_source_transaction()](extract_projects.py). Restoration or later temporary-directory
    cleanup can fail and leave changed sources. The caller's working directory is
    restored on every exit.
    Validation, splitting, file, and encoding errors propagate.
    """
    caller_directory = os.getcwd()
    try:
        if not block.no_check and not block.syntax_only:
            if block.prove_it and block.language != "ada":
                raise ValueError("Wrong language selected for prove button")
            if not block.buttons:
                raise ValueError("Expected at least 'no_button' indicator, got none!")
        with _source_transaction(block, project_dir, current_sources, source_cache,
                                 publish_cache=publish_cache) as (source_files, snapshot):
            block.source_files = [source.basename for source in source_files]
            block.effective_sources = snapshot
            with tempfile.TemporaryDirectory(prefix=".example-", dir=project_dir) as temporary:
                candidate = Path(temporary)
                for filename in sorted(snapshot):
                    shutil.copy2(project_dir / "latest" / filename, candidate / filename)
                os.chdir(candidate)
                if not block.no_check and not block.syntax_only:
                    if block.run_it:
                        block.project_main_file = (block.main_file if block.main_file
                                                   is not None else block.source_files[-1])
                    if block.compile_it:
                        block.project_filename = write_project_file(
                            block.project_main_file, block.compiler_switches,
                            spark_mode=False)
                    if block.prove_it:
                        block.spark_project_filename = write_project_file(
                            block.project_main_file, block.compiler_switches,
                            spark_mode=True)
                names = {p.name for p in candidate.iterdir() if p.is_file()}
                encoded = identities.example_bytes(candidate, block, names)
                block.accumulated_text_hash = hashlib.sha512(encoded).hexdigest()
                block.accumulated_text_hash_short = hashlib.md5(encoded).hexdigest()
                yield source_files, candidate, names, encoded
                os.chdir(caller_directory)
    finally:
        os.chdir(caller_directory)


def _current_examples(project_blocks: list[tuple[int, blocks.CodeBlock]],
                      project_dir: Path,
                      source_cache: extraction_cache.SourceCache
                      ) -> tuple[dict[str, tuple[blocks.CodeBlock, bytes]], list[str]]:
    """Prepare all current example references for a selected project.

    Every current block contributes its accumulated files, including blocks before
    and after the selection. Copies of the parsed models and private temporary
    files keep validation separate from saved examples and the public latest
    directory. The split cache can be read but no entries are published.

    The returned pair contains a mapping from `accumulated_text_hash_short`
    to prepared blocks and their canonical input bytes, and a list of errors.
    Errors name failed source locations or both locations of duplicate or
    colliding examples. Any error makes the set unsuitable for reconciliation,
    so the caller preserves the project's earlier output.
    Temporary-directory creation and cleanup errors propagate.
    """
    examples: dict[str, tuple[blocks.CodeBlock, bytes]] = {}
    errors: list[str] = []
    with tempfile.TemporaryDirectory(prefix=".validate-", dir=project_dir) as temporary:
        current_sources: set[str] = set()
        for _, original in project_blocks:
            block = copy.deepcopy(original)
            try:
                with _complete_example(block, Path(temporary), current_sources,
                                       source_cache, publish_cache=False) as expanded:
                    source_files, _, _, encoded = expanded
                current_sources.update(source.basename for source in source_files)
                assert block.accumulated_text_hash_short is not None
                earlier = examples.get(block.accumulated_text_hash_short)
                if earlier is not None:
                    previous, other_bytes = earlier
                    kind = "Duplicate complete example" if other_bytes == encoded else "MD5 collision"
                    errors.append(f"{kind} in project {block.project}: "
                                  f"{previous.rst_file}:{previous.line_start} and "
                                  f"{block.rst_file}:{block.line_start} ({block.accumulated_text_hash_short})")
                else:
                    examples[block.accumulated_text_hash_short] = (block, encoded)
            except Exception as error:
                errors.append(f"{block.rst_file}:{block.line_start}: {error}")
    return examples, errors


def _refresh_unselected(project_dir: Path,
                        examples: dict[str, tuple[blocks.CodeBlock, bytes]]) -> list[Path]:
    """Refresh locations for intact current examples without emitting new ones.

    examples comes from a successful [_current_examples()](extract_projects.py)
    evaluation. Only an existing directory whose metadata names the same source,
    project, and both accumulated digests and whose canonical files/settings
    match is updated. Source
    files, generated configuration, and checking logs are left in place. Missing,
    unreadable, or changed examples are skipped. Metadata writing errors propagate.
    The returned metadata paths identify existing current examples so the
    catalog can retain compatible saved checking results. No earlier
    and current source positions are matched to each other.
    """
    verified: list[Path] = []
    for public_md5, (block, encoded) in examples.items():
        if block.active:
            continue
        directory = project_dir / public_md5
        if directory.is_symlink() or not directory.is_dir():
            continue
        try:
            saved = blocks.CodeBlock.from_json_file(str(directory / constants.BLOCK_INFO_FILENAME))
            if (saved is None or saved.project != block.project or
                    not isinstance(saved.rst_file, str) or
                    identities.source_path(saved.rst_file) != block.rst_file or
                    saved.accumulated_text_hash != block.accumulated_text_hash or
                    saved.accumulated_text_hash_short != public_md5):
                continue
            if identities.saved_example_bytes(directory, saved) != encoded:
                continue
        except (OSError, ValueError, TypeError):
            continue
        block.active = saved.active
        metadata = directory / constants.BLOCK_INFO_FILENAME
        block.to_json_file(str(metadata))
        verified.append(metadata)
    return verified


def _release_moved_example(root: Path, owner: str, reference: str, project: str,
                           directory: Path, cache: extraction_cache.SourceCache) -> bool:
    """Release a catalog-owned example only when its in-scope source dropped it."""
    store = inventory.Inventory(root, source_names=[owner])
    if not store.catalog.exists:
        # Import public records from older builds before transferring ownership.
        store.save()
    entry = store.sources.get(owner)
    if entry is None or (reference not in entry["records"] and
                         reference not in entry.get("retained_records", {})):
        return False
    data = Path(owner).read_bytes()
    if inventory.digest(data) == entry["source_hash"] and entry["complete"]:
        return False
    text = data.decode("utf-8").replace("\r\n", "\n").replace("\r", "\n")
    candidates = [(i, block) for i, block in enumerate(blocks.Block.get_blocks_from_rst(owner, text))
                  if isinstance(block, blocks.CodeBlock) and block.language in ("ada", "c")
                  and block.project == project]
    if candidates:
        current, errors = _current_examples(candidates, directory, cache)
        if errors or Path(reference).parent.name in current:
            return False
    store.release_record(owner, reference)
    return not (root / reference).parent.exists()


def analyze_file(rst_file: str, extracted_projects_list_file: str | None = None,
                 *, refreshing_sources: frozenset[str] = frozenset()) -> bool:
    """Extract one document's code examples below the current working directory.

    The function holds [execution.extract_build()](execution.py) while loading
    source ownership, changing files, and saving the catalog and selection, so
    concurrent extractors cannot claim the same destination.

    Source files accumulate separately for each project in this document. Each
    active block gets its own copy of the sources available through that point,
    plus a block_info.json description. The public reference,
    `accumulated_text_hash_short`, covers the complete named files and requested
    operations, including generated project files.
    Identical displayed text can therefore have distinct references when its
    earlier dependencies differ. Distinct source blocks producing the same
    complete example within a project cause an error naming both locations.
    Reprocessing the same source block is allowed. The function replaces
    damaged file copies; intact directories retain their earlier checking data.

    If the module's code_block_at setting selects one block, the function still
    prepares every block in that project privately before publication. Failure
    or a duplicate rejects the project's update and preserves its earlier output.
    A successful validation supplies the complete set of current example paths.
    Only active blocks emit new directories. Intact unselected examples
    retain their files and logs while their diagnostic locations are refreshed.
    The catalog retains full checking results when [record_fingerprint()](inventory.py)
    is unchanged; [cache.can_reuse()](cache.py) independently validates reuse.
    Earlier paths absent from the current set are removed when the
    [inventory](inventory.py) saves the update. Cleanup compares saved paths
    with the current set of example paths from the full project.
    Projects outside the selection retain their earlier output, except projects
    absent entirely from the current document. Full extraction also removes
    obsolete output from this source before saving its inventory entry. Inventory
    reconciles removed or renamed projects and sources with no supported blocks.
    Unrelated source records remain in place.

    Args:
        rst_file (str): Document to read; a relative path is based on the
            current working directory, which must be the build root.
        extracted_projects_list_file (str, optional): Selection file to update
            with this source's successfully emitted block-info paths. Existing
            entries for other source files are retained. None writes no
            selection. Relative paths are interpreted from the build root.

    Returns:
        bool: True if any attempted block failed extraction, declaration validation,
        or output writing, or a targeted project's complete preparation failed.
        False means no handled failure occurred. A full run attempts later blocks
        after a handled failure; a targeted run skips projects whose preparation fails.

    Raises:
        SystemExit: If a block to be processed has no project name.

    Note:
        After a block failure with successful recovery, its source changes
        are excluded and later blocks use the last successfully accumulated
        sources. Later blocks report preceding failures and are saved for
        diagnostic checking when their own extraction succeeds. The failed block
        emits no selected record. The function removes its partially written
        directory. Successful earlier examples are not
        rolled back. Full source reconciliation removes obsolete example
        directories and retains destinations protected after a collision.
        During full extraction, project cleanup warns and preserves an obsolete
        example missing from the inventory if its saved contents cannot be verified.

        Blocks with no_check or syntax_only set skip the requirement for a
        nonempty buttons list and the restriction that proof requests use Ada.
        Their source extraction must still succeed.

        Errors reading the input or reading or writing the selection file
        propagate. Restoring sources, removing saved output, or cleaning
        temporary tool environments can also fail; errors outside the per-block
        handler propagate. Failed source restoration or temporary-directory
        cleanup can leave partially changed sources. The function restores the
        caller's working directory on normal return and when an exception
        propagates. [example_bytes()](identities.py) describes complete inputs,
        and [Inventory.replace_source()](inventory.py) describes catalog cleanup
        using current example paths.
        The [staging
        explanation](../../ARCHITECTURE.md#handling-extraction-failures)
        describes the helpers' separate recovery responsibilities. The module's
        force_extraction setting bypasses loading previously split source
        contents, while still allowing successful fresh results to be cached.
        Derived input information is saved as CodeBlock.extraction when
        available; it is excluded from checking-result reuse decisions.

        The inventory records the digest of the original input bytes before
        decoding and newline normalization. A successful full extraction is
        complete, including an empty source; targeted and failed runs are
        incomplete. Its source entry is saved before any optional selection is
        enriched and written. The catalog transaction precedes its JSON export.
        Occurrence writes and the earlier per-project cleanup happen outside
        that transaction. Inventory's final cleanup of obsolete saved paths
        runs only after its source-generation and summary comparisons succeed,
        before commit. A conflict at that stage prevents that final cleanup,
        but does not undo earlier extraction writes or per-project removals.
        Filesystem removals are not restored if a later database or export
        operation fails.

        If an Exception or SystemExit escapes processing, the wrapper attempts
        to invalidate this source's current inventory records while retaining
        the source and paths of earlier output for cleanup. It reports OSError,
        ValueError, or TypeError from that attempt and re-raises the original
        processing error. Other invalidation errors can propagate instead.
        Initial inventory loading occurs before this handler and can fail
        without invalidation. It loads only this source's snapshot and
        generation from an existing catalog; without one, legacy inventory JSON
        is validated in full. Extraction creates no successful checking
        summary. See the optional [inventory
        explanation](../../ARCHITECTURE.md#tracking-sources-across-extractions)
        for full and targeted cleanup and the separate saves. Source-level
        [extraction_cache.source_provenance()](extraction_cache.py) is saved
        independently of per-block splitting inputs, including when the
        document emits no supported block. Incremental selection can use this
        information to validate a retained empty source.
    """

    caller_directory = os.getcwd()
    with execution.extract_build(caller_directory):
        source_inventory = inventory.Inventory(caller_directory, source_names=[rst_file])
        try:
            return _analyze_file(rst_file, extracted_projects_list_file, source_inventory, refreshing_sources)
        except (Exception, SystemExit):
            try:
                source_inventory.invalidate_source(rst_file)
            except (OSError, ValueError, TypeError) as error:
                fmt_utils.error(rst_file, "Source inventory could not be invalidated: " + str(error))
            raise
        finally:
            os.chdir(caller_directory)


def _analyze_file(rst_file: str, extracted_projects_list_file: str | None,
                  source_inventory: inventory.Inventory, refreshing_sources: frozenset[str]) -> bool:
    """Extract one document using the current directory as the build root.

    This implementation is called by [analyze_file()](extract_projects.py). It reads
    rst_file, processes the relevant projects, and updates
    extracted_projects_list_file when supplied. Relative input and selection paths
    use the build root. The required source_inventory is the
    [inventory.Inventory](inventory.py) loaded by the public wrapper for that same
    root, scoped to this source. This helper uses it to reconcile and save this
    source's records without loading unrelated catalog source payloads.

    The helper returns True after a handled block failure or a targeted-project
    preparation error; otherwise it returns False. Full extraction attempts later
    blocks after a handled failure using the available sources for diagnostics.
    Targeted extraction skips projects whose preparation fails. Only completed
    active examples enter the emitted selection; verified existing unselected
    examples also enter the catalog update. It saves the source's byte digest and full/partial
    completion state after processing blocks, before enriching and writing an
    optional selection. Earlier successful output is not rolled back after a later
    failure. Per-project cleanup also precedes the inventory transaction. The
    inventory's final obsolete-record cleanup runs inside that transaction after
    concurrent-change checks; neither a database rollback nor an export failure
    restores removed directories.

    Input, selection, cleanup, and inventory errors can propagate. This helper does
    not guarantee restoration of the caller's working directory or invalidate
    inventory after an unhandled error; the public wrapper supplies those steps.
    """
    analysis_error = False
    rst_file = identities.source_path(rst_file)

    raw_content = Path(rst_file).read_bytes()
    content = raw_content.decode("utf-8").replace("\r\n", "\n").replace("\r", "\n")

    parser_warnings = []

    def warn(message):
        parser_warnings.append(message)
        print(message)

    all_blocks = list(enumerate(filter(
        lambda b: b.language in ["ada", "c"] if isinstance(b, blocks.CodeBlock) else True,
        blocks.Block.get_blocks_from_rst(rst_file, content, warning=warn)
    )))

    code_blocks = [(i, b) for i, b in all_blocks if isinstance(b, blocks.CodeBlock)]

    if code_block_at:
        for i, block in code_blocks:
            block.active = False
            if block.line_start < code_block_at < block.line_end:
                block.active = True

    projects = dict()

    extr_prjs = None
    if extracted_projects_list_file is not None:
        if os.path.exists(extracted_projects_list_file):
            extr_prjs = ProjectsList.from_json_file(extracted_projects_list_file)
            if verbose:
                print ("Extracted list of projects from existing JSON file.")
        else:
            extr_prjs = ProjectsList(records={})
            if verbose:
                print ("JSON file with list of projects will be created.")

    selected_projects = {b.project for _, b in code_blocks if b.active}

    for (i, b) in code_blocks:
        if b.project not in selected_projects:
            continue

        if b.project is None:
            print ("Error: project not set in {} at line {}".format(
                rst_file, str(b.line_start)))
            exit(1)

        if not b.project in projects:
            projects[b.project] = list()
        projects[b.project].append((i, b))

    work_dir = os.getcwd()
    source_cache = extraction_cache.SourceCache(work_dir, force=force_extraction)
    emitted_records: list[str] = []
    verified_records: list[str] = []
    current_references: set[str] = set()
    preserved_records: set[str] = set()
    previous = source_inventory.sources.get(rst_file, {})
    owned_records = {**previous.get("retained_records", {}),
                     **previous.get("records", {})}
    if code_block_at:
        current_projects = {b.project for _, b in code_blocks}
        preserved_records.update(
            reference for reference, row in owned_records.items()
            if row["block"]["project"] in current_projects - selected_projects)

    for project in projects:
        if extr_prjs is not None:
            extr_prjs.add(project)

        latest_project_dir = "latest"

        project_dir = get_project_dir(project)
        os.makedirs(project_dir, exist_ok=True)
        current_examples: dict[str, tuple[blocks.CodeBlock, bytes]] = {}
        if code_block_at:
            current_examples, preparation_errors = _current_examples(
                projects[project], Path(work_dir) / project_dir, source_cache)
            if preparation_errors:
                analysis_error = True
                for error in preparation_errors:
                    fmt_utils.error(rst_file, error)
                preserved_records.update(
                    reference for reference, row in owned_records.items()
                    if row["block"]["project"] == project)
                continue
            current_references.update(
                (Path(project_dir) / public_md5 / constants.BLOCK_INFO_FILENAME).as_posix()
                for public_md5 in current_examples)
        if verbose:
            print("Project directory already exists: " + project_dir)
            print("Removing 'latest'...")
        shutil.rmtree(Path(project_dir) / latest_project_dir, ignore_errors=True)
        current_sources: set[str] = set()
        emitted_directories: set[Path] = set()
        preserved_directories: set[Path] = set()
        last_active = max(i for i, block in projects[project] if block.active)
        seen_examples: dict[str, tuple[blocks.CodeBlock, bytes]] = {}
        accumulation_failures: list[blocks.AccumulationFailure] = []

        if verbose:
            print(fmt_utils.header("Checking project {}".format(project)))
            print("Number of code blocks: {}".format(len(projects[project])))

        for i, block in projects[project]:
            if i > last_active:
                break
            if isinstance(block, blocks.ConfigBlock):  # pragma: no cover
                current_config.update(block)
                continue

            loc = "at {}:{} (code block #{})".format(
                rst_file, block.line_start, i)
            publishing_directory: Path | None = None

            def print_error(*error_args):
                fmt_utils.error(*error_args)

            def print_warning(*warning_args):
                fmt_utils.warning(*warning_args)

            if accumulation_failures:
                block.accumulation_failures = accumulation_failures.copy()
                locations = ", ".join(f"{rst_file}:{failure['line']}"
                                      for failure in accumulation_failures)
                print_error(loc, f"Source accumulation failed at {locations}. "
                                 "Continuing with available sources for diagnostics.")

            def prepare_project_block_dir(candidate: Path, names: set[str],
                                          encoded: bytes) -> Path:
                """Install complete files, preserving checks only for intact output.

                candidate contains the accumulated sources and generated
                configuration. `accumulated_text_hash_short` supplies the
                public directory name. Before publishing, the function
                compares `accumulated_text_hash` with the existing record.
                A readable destination owned by another document is preserved
                and reported as a duplicate or hash collision. Unchanged files
                for this document retain their checking output. Extraction
                replaces damaged or changed files.
                publishing_directory is set only after accepting the destination.
                Copying errors propagate to the per-block recovery handler.
                """
                nonlocal publishing_directory
                assert block.accumulated_text_hash_short is not None
                destination = directory / identities.example_directory_name(block)
                ref_block = blocks.CodeBlock.from_json_file(
                    str(destination / constants.BLOCK_INFO_FILENAME))
                reference = (destination / constants.BLOCK_INFO_FILENAME).relative_to(work_dir).as_posix()
                saved = ({"source": rst_file, "record": owned_records[reference]}
                         if reference in owned_records and "files" in owned_records[reference]
                         else (source_inventory.catalog.records(references=[reference]).get(reference)
                               if not destination.is_symlink() else None))
                if (ref_block is not None and not destination.is_symlink()
                        and ref_block.rst_file != rst_file and ref_block.rst_file in refreshing_sources
                        and (saved is None or saved["source"] == ref_block.rst_file)
                        and ref_block.project == project
                        and _release_moved_example(Path(work_dir), ref_block.rst_file, reference, project,
                                                   directory, source_cache)):
                    ref_block = saved = None
                if (ref_block is None and saved is not None and saved["source"] != rst_file):
                    preserved_directories.add(destination.resolve())
                    old = saved["record"]["block"]
                    raise ValueError(f"Example directory belongs to {saved['source']}:{old['line_start']}; "
                                     f"cannot replace it from {rst_file}:{block.line_start}")
                if (ref_block is not None and
                        (ref_block.project != project or
                         not isinstance(ref_block.rst_file, str) or
                         identities.source_path(str(Path(work_dir) / ref_block.rst_file)) != rst_file)):
                    preserved_directories.add(destination.resolve())
                    try:
                        same = identities.saved_example_bytes(destination, ref_block) == encoded
                    except OSError as error:
                        raise ValueError(f"Cannot compare {ref_block.rst_file}:{ref_block.line_start} "
                                         f"with {rst_file}:{block.line_start} in project {project}: "
                                         f"{error}") from error
                    kind = "Duplicate complete example" if same else "MD5 collision"
                    raise ValueError(f"{kind} in project {project}: "
                                     f"{ref_block.rst_file}:{ref_block.line_start} and "
                                     f"{rst_file}:{block.line_start} ({block.accumulated_text_hash_short})")
                expected = (blocks.CodeBlock(**saved["record"]["block"])
                            if saved is not None else ref_block)
                if (expected is not None and
                        (expected.accumulated_text_hash != block.accumulated_text_hash or
                         identities.example_settings(expected) != identities.example_settings(block) or
                         (saved is not None and saved["record"]["files"] !=
                          identities.source_snapshot(candidate, names)))):
                    preserved_directories.add(destination.resolve())
                    raise ValueError(f"MD5 collision in project {project}: "
                                     f"{expected.rst_file}:{expected.line_start} and "
                                     f"{rst_file}:{block.line_start} ({block.accumulated_text_hash_short})")
                if ref_block is not None:
                    try:
                        old_bytes = identities.saved_example_bytes(destination, ref_block)
                    except (OSError, ValueError):
                        old_bytes = None
                    if (old_bytes is not None and old_bytes != encoded and
                            hashlib.md5(old_bytes).hexdigest() == block.accumulated_text_hash_short):
                        preserved_directories.add(destination.resolve())
                        raise ValueError(f"MD5 collision in project {project}: "
                                         f"{ref_block.rst_file}:{ref_block.line_start} and "
                                         f"{rst_file}:{block.line_start} ({block.accumulated_text_hash_short})")
                publishing_directory = destination
                copy_sources = (ref_block is None or destination.is_symlink() or
                                ref_block.effective_sources != block.effective_sources)
                if destination.exists() and ref_block is None:
                    json_file = destination / constants.BLOCK_INFO_FILENAME
                    if json_file.is_file():
                        print_warning(
                            loc,
                            "Block info file could not be read and is "
                            "being rebuilt: {}. The example is still "
                            "extracted and the run was not cut short, "
                            "but something damaged this file "
                            "earlier".format(json_file))
                    else:
                        print_error(loc, "Directory exists, but no JSON info file: removing it...\n")
                if not copy_sources:
                    assert ref_block is not None
                    try:
                        actual = identities.example_bytes(destination, ref_block, names)
                        unexpected = {p.name for p in destination.iterdir()
                                      if p.is_file() and p.suffix in
                                      {".adb", ".ads", ".c", ".h", ".gpr", ".adc"}}
                        copy_sources = actual != encoded or not unexpected.issubset(names)
                    except OSError:
                        copy_sources = True
                if copy_sources:
                    if destination.is_symlink() or (destination.exists() and not destination.is_dir()):
                        destination.unlink()
                    elif destination.exists():
                        shutil.rmtree(destination)
                    destination.mkdir()
                    for filename in sorted(names):
                        shutil.copy2(candidate / filename, destination / filename)
                return destination

            try:
                directory = Path(work_dir) / project_dir
                with _complete_example(block, directory, current_sources, source_cache) as expanded:
                    source_files, candidate, names, encoded = expanded
                    assert block.accumulated_text_hash_short is not None
                    if (not block.accumulation_failures and
                            block.accumulated_text_hash_short in seen_examples):
                        earlier, earlier_bytes = seen_examples[block.accumulated_text_hash_short]
                        kind = ("Duplicate complete example" if earlier_bytes == encoded
                                else "MD5 collision")
                        raise ValueError(f"{kind} in project {project}: "
                                         f"{earlier.rst_file}:{earlier.line_start} and "
                                         f"{rst_file}:{block.line_start} ({block.accumulated_text_hash_short})")
                    if block.active:
                        destination = prepare_project_block_dir(candidate, names, encoded)
                        os.chdir(destination)
                        if block.no_check and verbose:
                            print("Skipping code block {}".format(loc))
                        block.to_json_file()
                    os.chdir(work_dir)
                if not block.accumulation_failures:
                    seen_examples[block.accumulated_text_hash_short] = (block, encoded)
                current_sources.update(source.basename for source in source_files)
                if publishing_directory is not None:
                    emitted_directories.add(publishing_directory.resolve())
                    reference = (publishing_directory / constants.BLOCK_INFO_FILENAME).relative_to(work_dir).as_posix()
                    emitted_records.append(reference)
            except Exception as error:
                analysis_error = True
                message = str(error)
                accumulation_failures.append({
                    "line": block.line_start,
                    "text_hash": block.text_hash or None,
                    "message": message,
                })
                print_error(loc, message)
                os.chdir(work_dir)
                if publishing_directory is not None and os.path.lexists(publishing_directory):
                    if publishing_directory.is_symlink():
                        publishing_directory.unlink()
                    else:
                        shutil.rmtree(publishing_directory)
                print("Error while updating code for the block, continuing with next one!")
            finally:
                os.chdir(work_dir)

        os.chdir(work_dir)
        if code_block_at:
            verified_records.extend(
                path.relative_to(work_dir).as_posix()
                for path in _refresh_unselected(Path(work_dir) / project_dir, current_examples))
        preserved_records.update(
            (directory / constants.BLOCK_INFO_FILENAME).relative_to(work_dir).as_posix()
            for directory in preserved_directories)
        if not code_block_at:
            for directory in (Path(work_dir) / project_dir).iterdir():
                if (not directory.is_dir() or directory.name == latest_project_dir or
                        directory.resolve() in (emitted_directories | preserved_directories)):
                    continue
                metadata = directory / constants.BLOCK_INFO_FILENAME
                reference = metadata.relative_to(work_dir).as_posix()
                earlier = owned_records.get(reference)
                try:
                    try:
                        info = json.loads(metadata.read_text(encoding="utf-8"))
                    except FileNotFoundError:
                        # A project may contain subprojects without block metadata.
                        if (not metadata.is_symlink() and
                                (not re.fullmatch(r"(?:incomplete-)?[0-9a-f]{32}", directory.name) or
                                 (directory / latest_project_dir).is_dir())):
                            continue
                        raise
                    if not isinstance(info, dict):
                        raise ValueError(f"{metadata.name} must contain a JSON object")
                    stored_source = info.get("rst_file")
                    stored_project = info.get("project")
                    if (not isinstance(stored_source, str) or not stored_source or
                            not isinstance(stored_project, str) or not stored_project):
                        raise ValueError(f"{metadata.name} must name a source document and project")
                    if (stored_project != project or
                            identities.source_path(stored_source) != rst_file):
                        continue
                    if earlier is None:
                        saved_block = blocks.CodeBlock(**info)
                        if (saved_block.accumulated_text_hash_short is None or
                                identities.example_directory_name(saved_block) != directory.name):
                            name_source = ("diagnostic block's location and inputs"
                                           if saved_block.accumulation_failures else
                                           "accumulated_text_hash_short")
                            raise ValueError(f"{name_source} does not match the directory name")
                        current_hash = hashlib.sha512(
                            identities.saved_example_bytes(directory, saved_block)).hexdigest()
                        if current_hash != saved_block.accumulated_text_hash:
                            raise ValueError(f"recalculated accumulated_text_hash does not match {metadata.name}")
                    else:
                        saved = earlier["block"]
                        if (info.get("accumulated_text_hash_short") != saved["accumulated_text_hash_short"] or
                                info.get("accumulated_text_hash") != saved["accumulated_text_hash"] or
                                stored_project != saved["project"]):
                            continue
                except (OSError, ValueError, TypeError, RuntimeError) as error:
                    # Inventory cleanup reports failures for directories it already knows.
                    if earlier is None:
                        fmt_utils.warning(str(directory),
                                          f"Project cleanup skipped the example directory: {error}")
                    continue
                if directory.is_symlink():
                    directory.unlink()
                else:
                    shutil.rmtree(directory)

    source_inventory.replace_source(
        rst_file, inventory.digest(raw_content), [*emitted_records, *verified_records],
        complete=not analysis_error and not bool(code_block_at),
        partial=bool(code_block_at),
        extraction=extraction_cache.source_provenance(),
        current_references=current_references if code_block_at else None,
        preserved=preserved_records, parser_warnings=parser_warnings)

    if extr_prjs is not None and extracted_projects_list_file is not None:
        extr_prjs.replace_records(rst_file, emitted_records, work_dir)
        extr_prjs.to_json_file(extracted_projects_list_file)

    return analysis_error

if __name__ == "__main__":  # pragma: no cover
    import argparse

    # prog is the name this command is installed under. Without it,
    # argparse advertises the module path instead, which is not what a
    # user types, and which is long enough to distort the usage line.
    parser = argparse.ArgumentParser(prog='extract-code',
                                     description=__doc__)
    parser.add_argument('rst_files', type=str, nargs="+",
                        help="Source files; incremental modes also accept directory scope")
    parser.add_argument('--build-dir', '-B', type=str, default=None,
                        help='Dir in which to build code')
    parser.add_argument('--extracted_projects', type=str, default=None,
                        help='JSON file containing list of extracted projects')

    parser.add_argument('--verbose', '-v', action='store_true',
                        help='Show more information')

    parser.add_argument('--all-diagnostics', '-A', action='store_true')
    parser.add_argument('--code-block-at', type=int, default=0)
    parser.add_argument('--max-columns', type=int, default=0)
    parser.add_argument('--force-extraction', action='store_true',
                        help='Split sources again; incremental modes refresh every present source discovered in scope')

    parser.add_argument('--check-unchanged', action='store_true',
                        help='Include retained records from unchanged in-scope documents in the checking selection')

    mode = parser.add_mutually_exclusive_group()
    mode.add_argument('--changed-files', nargs='+', metavar='PATH',
                      help='Changed paths inside scope; place source scope before this option')
    mode.add_argument('--by-content', action='store_true',
                      help='Compare source bytes with the retained extraction, without Git change hints')
    mode.add_argument('--since-commit', metavar='REV',
                      help='Select scoped Git changes from REV to the current working tree')

    args = parser.parse_args()
    incremental_mode = args.by_content or args.changed_files is not None or args.since_commit is not None
    if args.check_unchanged and (not incremental_mode or args.extracted_projects is None):
        parser.error('--check-unchanged requires an incremental mode and --extracted_projects')
    if incremental_mode and args.code_block_at:
        parser.error('incremental extraction cannot be combined with --code-block-at')

    args.rst_files = [os.path.abspath(f) for f in args.rst_files]

    verbose = args.verbose
    code_block_at = args.code_block_at
    force_extraction = args.force_extraction
    extracted_projects = args.extracted_projects
    build_dir = args.build_dir

    if extracted_projects is None and \
       build_dir is None:
        print("ERROR: at least --extracted_projects or --build-dir should be specified (or both).")
        exit(1)

    if extracted_projects:
        extracted_projects = os.path.abspath(extracted_projects)

    if build_dir is None:
        assert extracted_projects is not None  # guaranteed by the exit(1) above
        build_dir = os.path.dirname(extracted_projects)
        if build_dir == '': ## Special case: no directory in path
            build_dir = os.getcwd()
        if verbose:
            print("Build directory is set to: " + build_dir)

    build_dir = os.path.abspath(build_dir)
    removed_sources: list[str] = []
    retained_records: dict[str, list[str]] = {}
    parser_warnings = {}
    source_scope = [Path(name).resolve() for name in args.rst_files]
    if incremental_mode:
        try:
            selection = incremental.select(
                build_dir, args.rst_files, changed_files=args.changed_files,
                since_commit=args.since_commit, force=force_extraction, by_content=args.by_content)
        except (OSError, ValueError, TypeError, RuntimeError, RecursionError) as error:
            fmt_utils.error("Incremental selection", str(error))
            exit(1)
        args.rst_files = selection.changed
        removed_sources = selection.removed
        if args.check_unchanged:
            retained_records = selection.retained_records
        parser_warnings = selection.warnings
        if verbose or not args.by_content:
            for source, reason in selection.reasons.items():
                print("Incremental extraction: " + source + ": " + reason)

    if not os.path.exists(build_dir):
        os.makedirs(build_dir)

    test_error = False

    if extracted_projects is not None:
        try:
            initial = ProjectsList(records={}, sources={} if incremental_mode else None)
            if retained_records:
                initial.records = retained_records
                initial.refresh_inventory(build_dir)
            initial.to_json_file(extracted_projects)
        except (OSError, ValueError, TypeError) as error:
            fmt_utils.error(extracted_projects, str(error))
            test_error = True
            extracted_projects = None

    os.chdir(build_dir)

    for source in removed_sources:
        try:
            inventory.Inventory(build_dir).remove_source(source)
        except (OSError, ValueError, TypeError, RuntimeError) as error:
            fmt_utils.error(source, str(error))
            test_error = True

    refreshing_sources = frozenset(identities.source_path(f) for f in args.rst_files) if not code_block_at else frozenset()
    sources = args.rst_files
    if args.by_content:
        # Keep positional order for diagnostics, including when a mixture of
        # retained and freshly parsed sources emits warnings.
        positions = {path: i for i, path in reversed(list(enumerate(source_scope)))}

        def source_order(name):
            path = Path(name)
            return min(positions[p] for p in (path, *path.parents) if p in positions), name

        sources = sorted(set(sources) | parser_warnings.keys(), key=source_order)
    elif parser_warnings:
        sources = sorted(set(sources) | parser_warnings.keys())
    for f in sources:
        if f in parser_warnings:
            for message in parser_warnings[f]:
                print(message)
            continue
        try:
            analysis_error = analyze_file(f, extracted_projects, refreshing_sources=refreshing_sources)
        except (OSError, ValueError, TypeError) as error:
            fmt_utils.error(f, str(error))
            analysis_error = True
        test_error = test_error or analysis_error

    if test_error:
        fmt_utils.simple_error("TEST ERROR")
        exit(1)
    elif verbose:
        fmt_utils.simple_success("TEST SUCCESS")
