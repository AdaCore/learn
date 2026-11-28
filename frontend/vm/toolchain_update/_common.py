"""Shared helpers for the toolchain-update scripts.

Nothing here is a CLI entry point -- this module exists so the individual
``toolchain_update_*`` scripts do not each reimplement the same small pieces:
reading and (crash-safely) writing the run's YAML files, and hashing a code
block's text for the unpin manifest.

Crash safety: every write in this process goes through ``atomic_write_yaml``,
which writes the new content to a temporary file in the same directory and
then renames it over the target. A rename within one filesystem is atomic,
so a reader (including a human looking at the file, or a crash partway
through a run) never observes a half-written file -- it sees either the
previous complete snapshot or the new one, never something in between. This
is what lets ``report.yaml``/``examples.yaml``/``unpin_manifest.yaml`` be
rewritten after every single unit of work without ever risking an invalid
file on disk.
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

# The class a content author puts on a block whose runtime output is known to
# vary between runs (a printed address, a random number, a clock read). The
# pipeline itself does not interpret it; toolchain_update_compare.py records
# it per example and the review tools show it, so a reviewer looking at a
# run-stage difference knows the content already expected one.
VARIABLE_OUTPUT_CLASS = "ada-run-expect-variable-output"


def find_directive_index(lines: list[str], before: int) -> int:
    """Locate the ``.. code::`` line a block's ``line_start`` descends from.

    ``CodeBlock.line_start`` (from ``blocks.py``) is not a fixed offset from
    the directive line: ``Block.get_blocks_from_rst`` advances it again when
    it passes a ``:class:`` line, so the directive sits one line further
    back for a block that has one than for a block that doesn't. Scanning
    backward for the directive itself is what stays correct either way --
    and it's the one piece of line-location logic every script here that
    edits or re-locates a ``.. code::`` block needs, so it lives here once
    rather than being redefined per script.

    Raises ``ValueError`` if no directive line is found, which signals a
    caller is working from a stale line number (e.g. the file has changed
    since whatever produced ``before`` was recorded).
    """
    for i in range(before - 1, -1, -1):
        if DIRECTIVE_RE.match(lines[i]):
            return i
    raise ValueError(f"no '.. code::' line found before line {before}")


def utc_now_iso() -> str:
    """The current time, formatted the way every timestamp in these files is."""
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def normalize_path(path: str) -> str:
    """Canonicalize a source file path for use as a cross-script match key.

    ``toolchain_update_unpin.py`` is typically invoked with a relative
    ``--content-dir``, while ``block_info.json`` (read by
    ``toolchain_update_compare.py``) records whatever path the Makefile's
    own ``CONTENT_DIR`` resolved to, which is always absolute (it is built
    with ``$(abspath ...)``). Without normalizing both to the same form,
    ``unpin_manifest.yaml`` and ``examples.yaml`` would record the same file
    under two different-looking paths and never match as the same block.
    """
    return os.path.realpath(path)


def sha256_text(text: str) -> str:
    """A stable content hash for a code block's body.

    Used only to let a later step notice that a block's content has changed
    since it was recorded -- not compared against any hash computed
    elsewhere in the pipeline, so the algorithm is a free choice here.
    """
    return "sha256:" + hashlib.sha256(text.encode("utf-8")).hexdigest()


def block_checksum_at(rst_file: str, directive_line: int) -> str | None:
    """The body checksum of the block whose ``.. code::`` is at ``directive_line``.

    Re-parses the file with the pipeline's own block parser and returns
    ``sha256_text`` of the matching block's body, or ``None`` if no block
    starts at that line. This is what lets ``toolchain_update_apply.py``
    confirm that the block it is about to act on still has the body the
    comparison was run against, and lets ``toolchain_update_restore.py``
    warn when it doesn't.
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
    """Rewrite ``key = value`` lines under ``[section]``, touching nothing else.

    ``configparser.write`` was the first version of this: it drops the
    file's empty ``[DEFAULT]`` header and the column alignment of every key,
    so a run that changed nothing of substance still left ``toolchain.ini``
    showing as modified. Editing the value in place keeps the diff limited
    to the values that actually changed.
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
    """Point ``<default>/<tool>`` at ``<root>/<tool>/<version>`` for each tool.

    The VM finds a block's compiler through ``PATH``, which the Vagrantfile
    builds from ``<selected>/<tool>/bin`` (set per block, only for pinned
    blocks) followed by ``<default>/<tool>/bin``. ``<default>/<tool>`` is a
    symlink created once, at provisioning time, from the ``[default_version]``
    of that moment. Changing ``[default_version]`` in ``toolchain.ini`` alone
    therefore changes which version the *Python* side believes is the
    default, but not which compiler an unpinned block actually runs under.
    Every step that changes ``[default_version]`` has to re-point these links
    too, or the DUT run silently runs under the REF toolchain.

    Returns the new link targets, or ``None`` when the ``<default>``
    directory does not exist on this machine (a host without the toolchain
    tree, where only the ``.ini`` edit is meaningful). A version whose
    install directory is missing is an error, not a skip -- running without
    the toolchain installed would make the run meaningless.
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
    """Change ``[default_version]`` and re-point the VM's default symlinks.

    The single entry point every step that changes the default goes
    through (the provisional switch to the DUT, the restore to REF, and
    the permanent bump at apply time), so that none of them can forget the
    symlink half. The install check runs first, so a missing toolchain
    leaves the ``.ini`` untouched.
    """
    check_toolchains_installed(toolchain_ini, versions)
    set_ini_values(toolchain_ini, "default_version", versions)
    print(f"[default_version] in {toolchain_ini} set to {versions}")
    relink_default_toolchains(toolchain_ini, versions)


# The C-accelerated loader/dumper where PyYAML has them (libyaml): an
# examples.yaml for a full content run is well over a megabyte, and the pure
# Python implementation needs several seconds for it on every review decision
# and every compare flush. The output is the same YAML either way.
_BaseLoader = getattr(yaml, "CSafeLoader", yaml.SafeLoader)
_BaseDumper = getattr(yaml, "CSafeDumper", yaml.SafeDumper)


class _ReadableDumper(_BaseDumper):  # type: ignore[misc,valid-type]
    """A YAML dumper that renders multi-line strings as readable `|` blocks.

    Without this, a residual diff or an instructions paragraph with embedded
    newlines comes out as one folded, quoted scalar -- technically valid
    YAML, but unreadable for exactly the fields a human (or a cold-start AI
    reviewer) most needs to read clearly. Anchors/aliases are disabled too:
    a list that happens to be referenced from two places would otherwise
    come out as ``&id001`` / ``*id001``, which is correct YAML and
    unreadable.
    """

    def ignore_aliases(self, data: Any) -> bool:  # noqa: D102
        return True


def _str_representer(dumper: yaml.Dumper, data: str) -> yaml.ScalarNode:
    style = "|" if "\n" in data else None
    return dumper.represent_scalar("tag:yaml.org,2002:str", data, style=style)


_ReadableDumper.add_representer(str, _str_representer)


def atomic_write_yaml(path: str | Path, data: Any) -> None:
    """Write ``data`` as YAML to ``path``, never leaving a partial file.

    Writes to a sibling temporary file first, flushes and fsyncs it, then
    renames it over the target. The rename is what provides atomicity; the
    flush+fsync beforehand is what makes sure the temporary file's content
    actually reached disk before the rename makes it visible under the real
    name.
    """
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
    """Read a YAML file, returning ``default`` if it does not exist yet.

    A missing file is the ordinary state before the first write in a run,
    not an error -- every script that reads one of these files starts from
    whatever ``default`` makes sense for it (an empty list, an empty dict).
    """
    path = Path(path)
    if not path.is_file():
        return default
    with open(path, "r", encoding="utf-8") as f:
        data = yaml.load(f, Loader=_BaseLoader)
    return default if data is None else data


def pending_examples(examples: list[dict]) -> list[dict]:
    """Examples compare.py escalated that still need a final decision.

    Shared by every review tool (terminal, GUI, ...) and by
    ``toolchain_update_apply.py`` so "what's still pending" is defined
    exactly once. ``needs_investigation`` counts as pending: it parks an
    example rather than deciding it, and apply must not act on it.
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
    """Apply a human's review decision to one example record, in place.

    Shared by every review tool so each one updates ``status`` by the same
    rule rather than risking two slightly different ideas of what a
    decision means.
    """
    example["judgment"]["human_review"].update({
        "reviewer": reviewer, "decision": decision, "note": note,
        "timestamp": utc_now_iso(),
    })
    # The example's overall status reflects the human's call, not the raw
    # diff status anymore -- that's the whole point of escalation.
    if decision == "ignored_diff":
        example["status"] = "ignored_diff"
    elif decision == "failed":
        example["status"] = "failed"
    elif decision == "fixed":
        example["status"] = "fixed"
    # "needs_investigation" leaves status as "failed" (it counts against the
    # threshold until resolved) and keeps the example pending, so the review
    # tools bring it back and apply refuses to run while it's open.


DECISIONS = ["ignored_diff", "fixed", "failed", "needs_investigation"]
DECISION_LABELS = {
    "ignored_diff": "Ignored diff -- another benign, expected variation",
    "fixed": "Fixed -- accept the recorded change to the example's code; no pin",
    "failed": "Failed -- real regression; pin the older version for this example "
              "(the block loses its button, if it had one; a recorded fix is reverted)",
    "needs_investigation": "Needs investigation -- park it; stays pending until decided",
}


def fix_record(example: dict) -> dict | None:
    """The fix recorded for an example by toolchain_update_fix.py, if any
    (and not yet reverted)."""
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


# The two directories the Vagrantfile actually syncs between host and VM
# (see Vagrantfile's synced_folder lines) -- the repo root itself is not
# synced, which is also why a run's artifacts live under frontend/, not the
# repo root. Order matters only in that both are checked; neither is a
# prefix of the other.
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
    """Translate a path as the VM sees it back to this machine's path.

    Log paths in examples.yaml are recorded as seen from the VM (e.g.
    ``/vagrant/frontend/...``), since toolchain_update_compare.py runs
    there. Any review tool meant to run on the host (a GUI needs a
    display, which a plain SSH session into the VM doesn't have) needs
    this translation to actually open the files it's pointed at. A path
    not under either synced prefix is assumed to already be a host path
    (e.g. the whole pipeline was run locally, without a VM at all).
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
    """The full ``report.yaml`` ``summary`` block: counts, split by
    published/hidden, plus the proceed/abort decision.

    Shared between ``toolchain_update_compare.py`` (the first computation,
    right after comparing) and ``toolchain_update_recompute_report.py`` (run
    again after review resolves escalated examples) so both compute the
    decision the same way. They differ only in which ``examples`` list goes
    in -- every example compare.py couldn't resolve on its own starts
    ``status: failed`` and counts against the threshold until a review
    decision changes it to ``ignored_diff``, which is exactly why a decision
    made *after* compare.py ran has to be recomputed through here rather
    than trusted from compare.py's own first pass.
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
