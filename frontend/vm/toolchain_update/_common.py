"""Shared helpers for the toolchain update scripts.

Read and write run records, locate code blocks, and manage toolchain
defaults and review decisions.
"""

from __future__ import annotations

import configparser
import hashlib
import os
import re
import tempfile
from datetime import datetime, timezone
from pathlib import Path
from typing import Any

import yaml

DIRECTIVE_RE = re.compile(r"\s*\.\. code::")

TOOLS = ("gnat", "gnatprove", "gprbuild")

# Record the author's expectation of variable runtime output for reviewers.
VARIABLE_OUTPUT_CLASS = "ada-run-expect-variable-output"


def find_directive_index(lines: list[str], before: int) -> int:
    """Find the directive before the parser's recorded block start.

    A class option can change the offset from that start. Raise
    ``ValueError`` if no directive is found.
    """
    for i in range(before - 1, -1, -1):
        if DIRECTIVE_RE.match(lines[i]):
            return i
    raise ValueError(f"no '.. code::' line found before line {before}")


def utc_now_iso() -> str:
    """The current time, formatted the way every timestamp in these files is."""
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def normalize_path(path: str) -> str:
    """Resolve a source path so records can match across the update scripts."""
    return os.path.realpath(path)


def sha256_text(text: str) -> str:
    """Hash a code block's body to detect changes after it was recorded."""
    return "sha256:" + hashlib.sha256(text.encode("utf-8")).hexdigest()


def block_checksum_at(rst_file: str, directive_line: int) -> str | None:
    """Parse the file and hash the block body at the given directive line.

    Return ``None`` if the directive does not identify a block.
    """
    from rst_code_example_pipeline import blocks as rst_blocks  # local: heavy import

    with open(rst_file, "r", encoding="utf-8") as f:
        source = f.read()
    lines = source.splitlines(keepends=True)
    for block in rst_blocks.Block.get_blocks_from_rst(rst_file, source):
        if not isinstance(block, rst_blocks.CodeBlock):
            continue
        try:
            if find_directive_index(lines, block.line_start) + 1 == directive_line:
                return sha256_text(block.text)
        except ValueError:
            continue
    return None


def block_file_range(lines: list[str], directive_index: int) -> tuple[int, int]:
    """``(start, end)`` such that ``lines[start:end]`` is the whole block whose
    ``.. code::`` is at ``directive_index``: the directive, its option lines,
    and the body up to (excluding) the first line of the next paragraph --
    exactly the lines the pipeline's parser assigns to the block
    (``CodeBlock.line_end``). Raises ``ValueError`` if no block starts there.
    """
    from rst_code_example_pipeline import blocks as rst_blocks  # local: heavy import

    source = "".join(lines)
    for block in rst_blocks.Block.get_blocks_from_rst("<memory>", source):
        if not isinstance(block, rst_blocks.CodeBlock):
            continue
        try:
            if find_directive_index(lines, block.line_start) == directive_index:
                return directive_index, block.line_end
        except ValueError:
            continue
    raise ValueError(f"no code block starts at line {directive_index + 1}")


class EditLedger:
    """Every line inserted or removed in ``content/`` during one run, so that
    line numbers recorded before the edits (examples.yaml, the unpin
    manifest, the lint's candidates) still find their block afterwards.

    Each entry says: in this file, right after the block whose directive was
    at this *original* line, ``delta`` lines appeared (negative: vanished).
    ``adjusted`` turns an original line number into the current one. Kept in
    ``line_shifts.yaml`` in the run directory, because more than one script
    edits content/ in a run (the fix script during review, apply afterward)
    and each has to see the others' edits.
    """

    FILENAME = "line_shifts.yaml"

    def __init__(self, run_dir: str | Path) -> None:
        self.path = Path(run_dir) / self.FILENAME
        self.entries: list[dict] = load_yaml(self.path, default={"edits": []})["edits"]

    def adjusted(self, rst_file: str, original_line: int) -> int:
        rst_file = normalize_path(rst_file)
        return original_line + sum(
            e["delta"] for e in self.entries
            if e["file"] == rst_file and e["at_line"] < original_line)

    def record(self, rst_file: str, original_line: int, delta: int, what: str) -> None:
        if delta == 0:
            return
        self.entries.append({"file": normalize_path(rst_file), "at_line": original_line,
                             "delta": delta, "what": what, "timestamp": utc_now_iso()})
        atomic_write_yaml(self.path, {"edits": self.entries})


# ---------------------------------------------------------------------------
# toolchain.ini: formatting-preserving edits, and the VM's default symlinks
# ---------------------------------------------------------------------------

def read_ini(path: str | Path) -> configparser.ConfigParser:
    config = configparser.ConfigParser()
    config.read(path)
    return config


def set_ini_values(path: str | Path, section: str, values: dict[str, str]) -> None:
    """Replace values in one INI section in place.

    Preserve the file's section headers and key alignment.
    """
    path = Path(path)
    with open(path, "r", encoding="utf-8") as f:
        lines = f.readlines()

    section_re = re.compile(r"^\s*\[(.+?)\]\s*$")
    in_section = False
    remaining = dict(values)
    for i, line in enumerate(lines):
        m = section_re.match(line)
        if m:
            in_section = (m.group(1).strip() == section)
            continue
        if not in_section:
            continue
        for key in list(remaining):
            km = re.match(rf"^(\s*{re.escape(key)}\s*=[ \t]*)(.*?)([ \t]*)(\r?\n?)$", line)
            if km:
                lines[i] = f"{km.group(1)}{remaining.pop(key)}{km.group(4)}"
                break
    if remaining:
        raise KeyError(f"{path}: no '{', '.join(remaining)}' key under [{section}]")

    with open(path, "w", encoding="utf-8") as f:
        f.writelines(lines)


def ini_versions(config: configparser.ConfigParser, section: str) -> dict[str, str]:
    return {tool: config[section][tool].strip() for tool in TOOLS}


def ini_toolchain_list(config: configparser.ConfigParser, tool: str) -> list[str]:
    return [v for v in re.split(r"\s+", config["toolchains"][tool].strip()) if v]


def relink_default_toolchains(toolchain_ini: str | Path,
                              versions: dict[str, str]) -> dict[str, str] | None:
    """Point each default link at the requested installed version.

    Return the link targets, or ``None`` if there is no default-link directory.
    A missing version is an error.
    """
    targets = check_toolchains_installed(toolchain_ini, versions, quiet=True)
    if targets is None:
        return None
    config = read_ini(toolchain_ini)
    default_dir = config["toolchain_path"]["default"].strip()

    for tool, target in targets.items():
        link = os.path.join(default_dir, tool)
        if os.path.isdir(link) and not os.path.islink(link):
            raise IsADirectoryError(f"{link} is a real directory, not a symlink; refusing to replace it")
        tmp = link + ".tmp"
        if os.path.lexists(tmp):
            os.unlink(tmp)
        os.symlink(target, tmp)
        os.replace(tmp, link)  # atomic swap, same effect as `ln -sfn`
        print(f"{link} -> {target}")
    return targets


def check_toolchains_installed(toolchain_ini: str | Path, versions: dict[str, str],
                               quiet: bool = False) -> dict[str, str] | None:
    """``{tool: install dir}`` for ``versions``, or ``None`` on a machine
    without the toolchain tree. Raises if a version is not installed."""
    config = read_ini(toolchain_ini)
    root = config["toolchain_path"]["root"].strip()
    default_dir = config["toolchain_path"]["default"].strip()
    if not os.path.isdir(default_dir):
        if not quiet:
            print(f"note: {default_dir} does not exist here -- toolchain.ini is "
                  f"updated, but there are no default symlinks to re-point on this machine.")
        return None
    targets: dict[str, str] = {}
    for tool, version in versions.items():
        target = os.path.join(root, tool, version)
        if not os.path.isdir(target):
            raise FileNotFoundError(
                f"{tool} {version} is not installed at {target}; install it "
                f"(frontend/vm/vm_cache_gnat_install.sh {tool} {version}) first")
        targets[tool] = target
    return targets


def set_default_versions(toolchain_ini: str | Path, versions: dict[str, str]) -> None:
    """Update the configured defaults and the VM's default links.

    Verify installation before changing the configuration.
    """
    check_toolchains_installed(toolchain_ini, versions)
    set_ini_values(toolchain_ini, "default_version", versions)
    print(f"[default_version] in {toolchain_ini} set to {versions}")
    relink_default_toolchains(toolchain_ini, versions)


# Use PyYAML's C loader and dumper when available to speed up run records.
_BaseLoader = getattr(yaml, "CSafeLoader", yaml.SafeLoader)
_BaseDumper = getattr(yaml, "CSafeDumper", yaml.SafeDumper)


class _ReadableDumper(_BaseDumper):  # type: ignore[misc,valid-type]
    """Render multiline YAML strings as blocks and omit aliases."""

    def ignore_aliases(self, data: Any) -> bool:  # noqa: D102
        return True


def _str_representer(dumper: yaml.Dumper, data: str) -> yaml.ScalarNode:
    style = "|" if "\n" in data else None
    return dumper.represent_scalar("tag:yaml.org,2002:str", data, style=style)


_ReadableDumper.add_representer(str, _str_representer)


def atomic_write_yaml(path: str | Path, data: Any) -> None:
    """Write YAML to a sibling temporary file and sync it before replacement."""
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)

    fd, tmp_name = tempfile.mkstemp(
        dir=str(path.parent), prefix=f".{path.name}.", suffix=".tmp"
    )
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as f:
            yaml.dump(
                data, f, Dumper=_ReadableDumper, sort_keys=False,
                default_flow_style=False, allow_unicode=True, width=100,
            )
            f.flush()
            os.fsync(f.fileno())
        # mkstemp creates the file with mode 0600; give it the mode a
        # plain open() would have produced, so the run's files are readable
        # the way the rest of the run directory is.
        umask = os.umask(0)
        os.umask(umask)
        os.chmod(tmp_name, 0o666 & ~umask)
        os.replace(tmp_name, path)
    except BaseException:
        # Best-effort cleanup of the temp file if the rename never happened.
        try:
            os.unlink(tmp_name)
        except OSError:
            pass
        raise


def load_yaml(path: str | Path, default: Any = None) -> Any:
    """Read YAML, returning the supplied default if the file is missing."""
    path = Path(path)
    if not path.is_file():
        return default
    with open(path, "r", encoding="utf-8") as f:
        data = yaml.load(f, Loader=_BaseLoader)
    return default if data is None else data


def pending_examples(examples: list[dict]) -> list[dict]:
    """Return escalated examples that still need a decision.

    Include examples marked ``needs_investigation``.
    """
    return [
        e for e in examples
        if e.get("disposition") == "escalated_to_human"
        and e.get("judgment", {}).get("human_review", {}).get("decision")
        in (None, "needs_investigation")
    ]


def example_label(example: dict) -> str:
    """``project (file.rst:line)`` -- unambiguous even when a project is built
    from several blocks, which a bare project name is not."""
    rst_file = example.get("rst_file") or ""
    return f"{example.get('project')}  ({os.path.basename(rst_file)}:{example.get('line')})"


def toolchain_summary(example: dict) -> str:
    """One line saying which versions each side actually ran under."""
    def fmt(side: str) -> str:
        tc = example.get(f"{side}_toolchain") or {}
        if not tc:
            return "?"
        return " ".join(
            f"{tool}={tc[tool][1]}{'(pinned)' if tc[tool][0] == 'selected' else ''}"
            for tool in TOOLS if tool in tc)
    return f"REF: {fmt('ref')}   DUT: {fmt('dut')}"


CHANGE_KIND_TEXT = {
    "regression": "regression -- the checker passed the block under REF and fails it under DUT",
    "improvement": "IMPROVEMENT -- the checker failed the block under REF and passes it under DUT "
                   "(a previously broken or needlessly pinned example now works)",
    "output_differs": "output differs -- the checker is satisfied on both sides",
    "still_failing": "still failing -- the checker fails the block on both sides, output differs",
    "unknown": "unknown -- no checker record on one side",
}


def change_summary(example: dict) -> str | None:
    """One line on how the checker's verdict moved, for the review tools."""
    kind = example.get("change_kind")
    if not kind:
        return None
    return f"Change: {CHANGE_KIND_TEXT.get(kind, kind)}"


def record_review_decision(example: dict, reviewer: str, decision: str, note: str) -> None:
    """Save the review decision and update the example's final status."""
    example["judgment"]["human_review"].update({
        "reviewer": reviewer, "decision": decision, "note": note,
        "timestamp": utc_now_iso(),
    })
    # The final status reflects the review decision.
    if decision == "ignored_diff":
        example["status"] = "ignored_diff"
    elif decision == "failed":
        example["status"] = "failed"
    elif decision == "fixed":
        example["status"] = "fixed"
    # "needs_investigation" keeps the example pending and counted as failed.


DECISIONS = ["ignored_diff", "fixed", "failed", "needs_investigation"]
DECISION_LABELS = {
    "ignored_diff": "Ignored diff -- another benign, expected variation",
    "fixed": "Fixed -- accept the recorded change to the example's code; no pin",
    "failed": "Failed -- real regression; pin the older version for this example "
              "(the block loses its button, if it had one; a recorded fix is reverted)",
    "needs_investigation": "Needs investigation -- park it; stays pending until decided",
}


def fix_record(example: dict) -> dict | None:
    """Return the example's recorded fix if it has not been reverted."""
    fix = example.get("judgment", {}).get("fix")
    if fix and not fix.get("reverted"):
        return fix
    return None


def decisions_for(example: dict) -> list[str]:
    """The decisions a reviewer may record for this example: ``fixed`` only
    makes sense when a fix was actually recorded."""
    return [d for d in DECISIONS if d != "fixed" or fix_record(example) is not None]


def fix_summary(example: dict) -> str | None:
    """A readable account of a recorded fix, for the review tools."""
    fix = fix_record(example)
    if fix is None:
        return None
    check = fix.get("dut_check") or {}
    verdict = "passed" if check.get("status_ok") else "FAILED"
    where = (f" in the earlier block at {os.path.basename(fix['block_rst'] or '')}"
             f"{':' if fix.get('block_rst') else 'line '}{fix['block_line']} of the same project"
             if fix.get("block_line") else "")
    lines = [f"A fix to the example's code{where} was recorded at {fix.get('timestamp')} "
             f"(checked under the candidate toolchain: {verdict}).",
             f"Description: {fix.get('description') or '(none)'}"]
    if fix.get("note_for_reviewer"):
        lines.append(f"Note for the reviewer: {fix['note_for_reviewer']}")
    lines.append("Diff of the block (original -> fixed):")
    lines.append(fix.get("diff") or "(no textual difference recorded)")
    return "\n".join(lines)


def prior_investigation_note(example: dict) -> str | None:
    """The note left by an earlier ``needs_investigation`` decision, if any."""
    hr = example.get("judgment", {}).get("human_review", {})
    if hr.get("decision") == "needs_investigation":
        return (f"Previously marked 'needs investigation' by {hr.get('reviewer')} "
                f"at {hr.get('timestamp')}: {hr.get('note') or '(no note)'}")
    return None


def prompt_decision(example: dict | None = None) -> tuple[str, str] | None:
    """A terminal prompt for a review decision. None means "quit".

    The numbering is stable (the position of each decision in ``DECISIONS``)
    even when a choice does not apply to this example and is left out.
    """
    offered = decisions_for(example) if example is not None else list(DECISIONS)
    print("\nDecision:")
    for i, d in enumerate(DECISIONS, start=1):
        if d in offered:
            print(f"  {i}) {DECISION_LABELS[d]}")
    print("  s) skip for now")
    print("  q) quit")
    choice = input("> ").strip().lower()
    if choice == "q":
        return None
    if choice == "s":
        return ("skip", "")
    index_by_choice = {str(i): d for i, d in enumerate(DECISIONS, start=1) if d in offered}
    if choice not in index_by_choice:
        print("Not a valid choice, skipping.")
        return ("skip", "")
    note = input("Reasoning / note (recorded with the decision): ").strip()
    return (index_by_choice[choice], note)


# VM and host paths for the synced directories declared in Vagrantfile.
SYNCED_DIRS = [
    ("/vagrant/frontend", "frontend"),
    ("/vagrant/content", "content"),
]


def repo_root(from_file: str) -> str:
    """The repo root, computed from a script's own path (pass ``__file__``).

    Every review tool lives at frontend/vm/toolchain_update/<script>.py, so
    the repo root is always three directories up from there.
    """
    here = os.path.dirname(os.path.abspath(from_file))
    return os.path.abspath(os.path.join(here, "..", "..", ".."))


def vm_path_to_host(path: str | None, root: str) -> str | None:
    """Translate paths under the VM's synced directories to host paths.

    Return other paths unchanged.
    """
    if path is None:
        return None
    for vm_prefix, host_subdir in SYNCED_DIRS:
        if path.startswith(vm_prefix + "/") or path == vm_prefix:
            rest = path[len(vm_prefix):].lstrip("/")
            return os.path.join(root, host_subdir, rest)
    return path


def read_full_log(path: str | None) -> str:
    """The complete content of a log file, or a placeholder if it's missing."""
    if path is None:
        return "(not available)"
    if not os.path.isfile(path):
        return f"(file not found: {path})"
    with open(path, "r", encoding="utf-8", errors="replace") as f:
        return f.read()


def _counts(examples: list[dict]) -> dict:
    passed = sum(1 for e in examples if e["status"] == "pass")
    ignored = sum(1 for e in examples if e["status"] == "ignored_diff")
    fixed = sum(1 for e in examples if e["status"] == "fixed")
    failed = sum(1 for e in examples if e["status"] == "failed")
    total = len(examples)
    failed_percent = round(100.0 * failed / total, 2) if total else 0.0
    return {"total": total, "passed": passed, "ignored_diff": ignored, "fixed": fixed,
            "failed": failed, "failed_percent": failed_percent}


def counts_line(counts: dict) -> str:
    """``N pass, N ignored_diff, N fixed, N failed`` -- one wording for every
    script that prints a summary."""
    return (f"{counts['passed']} pass, {counts['ignored_diff']} ignored_diff, "
            f"{counts['fixed']} fixed, {counts['failed']} failed")


def summarize_examples(examples: list[dict], threshold_percent: float) -> dict:
    """Count published and hidden examples and apply the failure threshold.

    Both comparison and review use the same decision rules.
    """
    published = [e for e in examples if not e["hidden"]]
    hidden = [e for e in examples if e["hidden"]]
    published_counts = _counts(published)
    decision = "proceed" if published_counts["failed_percent"] <= threshold_percent else "abort"
    return {
        "published": published_counts,
        "hidden": _counts(hidden),
        "decision": decision,
    }
