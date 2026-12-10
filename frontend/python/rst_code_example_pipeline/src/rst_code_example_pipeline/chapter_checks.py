"""Validate saved chapter results before scheduling individual example checks."""

from contextlib import ExitStack
from functools import lru_cache
import json
from pathlib import Path
import subprocess

from . import blocks, cache, catalog, checks, execution, fmt_utils, inventory, toolchain_setup
from .check_code_block import report_diagnostic, required_commands


class ChapterChecks:
    """Hold tool environments and compatible saved results for one check-code run."""

    def __init__(self, root: Path, max_columns: int):
        self.root = root
        self.catalog = catalog.Catalog(root)
        self.max_columns = max_columns
        self.resources = ExitStack()
        self.environments = {}
        self.tools = {}
        self.proof_identity = lru_cache(maxsize=None)(cache._proof_tools)
        self.revision = cache.checker_revision()
        self.pending = {}
        self.replays: dict[str, checks.BlockCheck | None] = {}
        self.has_error = False

    def _environment(self, block):
        """Probe each selected executable once, including across chapters."""
        selection = tuple(tuple(getattr(block, name + "_version")) for name in toolchain_setup.COMMANDS)
        if selection not in self.environments:
            env = self.resources.enter_context(toolchain_setup.environment(block))
            self.environments[selection] = env, {}
        env, banners = self.environments[selection]
        required = required_commands(block)
        key = (selection, block.language, block.compile_it, block.prove_it, required)
        if key not in self.tools:
            for name in sorted(cache.versioned_tools(block) - banners.keys()):
                binary = toolchain_setup.executable(name, env)
                banner = "<unknown>"
                if binary is not None:
                    try:
                        banner = subprocess.check_output(
                            [binary, "--version"], env=env, stderr=subprocess.STDOUT).decode().rstrip()
                    except (OSError, subprocess.CalledProcessError):
                        pass
                banners[name] = banner if name == "gnatprove" else banner.partition("\n")[0]
            self.tools[key] = (cache.tool_identities(block, banners, env, self.proof_identity)
                               if all(toolchain_setup.executable(name, env) for name in required) else None)
        return env, self.tools[key]

    def _saved_inputs(self, block, directory: Path, result):
        """Return the record and its current inputs if they can establish reuse."""
        if result is None or result.get("diagnostics") is None or not catalog.reusable_times(result):
            return None
        record = checks.BlockCheck(**result)
        try:
            if any(phase.logfile is not None and not (directory / phase.logfile).is_file()
                   for phase in record.checks.values()):
                return None
            env, tools = self._environment(block)
            if tools is not None:
                compiler = tools["gcc"][0] if "gcc" in tools else ""
                external = cache._external_inputs(block, compiler, env, directory)
                if external is not None:
                    return record, (tools, external, cache.source_hashes(block, directory))
        except (OSError, RuntimeError, TypeError, ValueError):
            # The ordinary checker handles unidentifiable inputs and unavailable tools.
            pass
        return None

    def _inspect(self, source: str, work: dict):
        """Read one extraction generation and return its replayable selected records.

        None denotes a partial or otherwise ineligible chapter. A missing member
        of a returned mapping needs an individual check. No-check declarations
        have a None result and can be skipped without running a worker.
        """
        snapshot = self.catalog.chapter_results(source)
        if snapshot is None:
            return None
        evidence, members, previous = snapshot
        if set(members) != work.keys() or any(block.accumulation_failures for block in work.values()):
            return None

        replay = {}
        saved = {}
        inputs = {}
        for reference, block in work.items():
            path = self.root / reference
            metadata, result = members[reference]
            if result is None and not block.no_check:
                continue
            with execution.check_record(path):
                data = path.read_bytes()
                if (inventory.digest(data) != metadata or
                        vars(blocks.CodeBlock(**json.loads(data))) != vars(block)):
                    raise catalog.ConflictError("Checked metadata changed: " + reference)
                if block.no_check:
                    replay[str(path)] = None
                else:
                    measured = self._saved_inputs(block, path.parent, result)
                    if measured is not None:
                        saved[reference], inputs[reference] = measured

        signature = inventory.fingerprint([self.revision, self.max_columns, inputs])
        hit = previous == signature and len(replay) + len(saved) == len(work)
        for reference, record in saved.items():
            path = self.root / reference
            if not hit:
                block = work[reference]
                tools, external, sources = inputs[reference]
                digest = cache.fingerprint(block, self.max_columns, tools, external, sources, self.revision)
                if not cache.can_reuse(record, digest, block, path.parent):
                    continue
            replay[str(path)] = record

        complete = len(replay) == len(work)
        if complete and not hit:
            self.catalog.set_chapter_complete(source, evidence, signature)
        elif previous is not None and not complete:
            self.catalog.set_chapter_complete(source, evidence, None)
        elif replay:
            current = self.catalog.chapter_results(source)
            if current is None or current[0] != evidence:
                raise catalog.ConflictError("Chapter changed during checking: " + source)
        return replay

    def _inspect_safely(self, source, records):
        try:
            return self._inspect(source, records)
        except (OSError, ValueError, TypeError) as error:
            fmt_utils.error(source, str(error))
            self.has_error = True
            return None

    def prepare(self, work, selected_sources):
        """Partition the full selection into saved results and checks still due."""
        if not self.catalog.exists:
            return
        names = self.catalog.source_names() if selected_sources is None else selected_sources
        sources = {name: {} for name in names}
        for _, block, filename in work:
            reference = Path(filename).relative_to(self.root).as_posix()
            sources.setdefault(block.rst_file, {})[reference] = block
        for source, records in sources.items():
            replay = self._inspect_safely(source, records)
            if replay is not None:
                self.replays.update(replay)
                if len(replay) < len(records):
                    self.pending[source] = records

    def finish(self):
        """Certify pending chapters from committed results after the workers finish."""
        for source, records in self.pending.items():
            self._inspect_safely(source, records)


def report_saved(result: checks.BlockCheck | None, block, verbose, all_diagnostics):
    """Report a saved outcome at the current block's location in work order."""
    location = f"at {block.rst_file}:{block.line_start}"
    if result is None:
        if verbose:
            print(f"Skipping code block {location} (code block hash: {block.accumulated_text_hash_short})")
        return False
    if verbose:
        print(f"Code block {location} already checked. Skipping...")
    assert result.diagnostics is not None
    for event in result.diagnostics:
        report_diagnostic(event, block, all_diagnostics)
    return not result.status_ok
