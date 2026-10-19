#! /usr/bin/env python3

"""GUI tool for working through examples escalated for human review.

**Primary review tool.** Run this on your own machine, not the VM: it needs
a display, which a plain SSH session into the epub VM doesn't have, and
the run directories (`.runs/` next to this script) live under `frontend/`,
one of the two paths the Vagrantfile actually syncs between the VM and the
host (`frontend` and `content` -- the repo root itself is not synced), so
the run's `examples.yaml` and logs are already visible here without needing
the VM at all. Requires
PySide6 -- see README.md for the install command.
(`toolchain_update_review_difftool.py`, which launches `meld`/`tkdiff`/etc.
per example, is the first fallback if a GUI toolkit isn't wanted;
`toolchain_update_review.py`, plain terminal text with no highlighting at
all, is the last resort.)

Shows, for each example `toolchain_update_compare.py` couldn't resolve on
its own: the generated instructions, the AI's first-pass verdict if one was
filled in, and -- for every stage that actually failed -- the full REF and
DUT output side by side (not just the truncated unified diff `examples.yaml`
also carries), read from the log files `compare.py` points at. The lines
that actually differ are shaded in both panes (tkdiff/meld-style, via
`difflib.SequenceMatcher`), so a reviewer isn't stuck eyeballing two long,
mostly-identical logs for the one line that changed. Submitting a decision
records it immediately (atomic rewrite of `examples.yaml`, same as the
terminal tool), so reviewing can be interrupted and resumed without losing
progress.

Log paths in `examples.yaml` are recorded as seen from the VM (e.g.
`/vagrant/frontend/vm/toolchain_update/.runs/...`), since `compare.py` runs there.
`vm_path_to_host` translates those back to this machine's paths using the
same two synced directories the Vagrantfile defines -- if a path doesn't
match either prefix, it's assumed to already be a host path (e.g. someone
ran the whole pipeline locally without a VM at all) and is used as-is.
"""

from __future__ import annotations

import argparse
import difflib
import getpass
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from _common import (  # noqa: E402
    DECISIONS, DECISION_LABELS, atomic_write_yaml, change_summary, decisions_for, example_label,
    fix_summary,
    load_yaml, pending_examples, prior_investigation_note, read_full_log,
    record_review_decision, repo_root, toolchain_summary, vm_path_to_host,
)

try:
    from PySide6.QtCore import Qt
    from PySide6.QtGui import (
        QColor, QFont, QPalette, QTextCharFormat, QTextCursor, QTextFormat,
    )
    from PySide6.QtWidgets import (
        QApplication, QComboBox, QFrame, QHBoxLayout, QLabel, QLineEdit,
        QListWidget, QMainWindow, QMessageBox, QPlainTextEdit, QPushButton,
        QSizePolicy, QSplitter, QTextEdit, QVBoxLayout, QWidget,
    )
except ImportError:
    print("error: PySide6 is not installed. Install it with:\n\n"
          "    pip install -r frontend/vm/toolchain_update/requirements-gui.txt\n\n"
          "(or use a fallback that needs nothing extra: "
          "toolchain_update_review_difftool.py for an external diff viewer, "
          "or toolchain_update_review.py for plain terminal text)", file=sys.stderr)
    raise SystemExit(1)


def _diff_format(edit: QPlainTextEdit) -> QTextCharFormat:
    """A highlight format with readable contrast against this widget's theme.

    Setting only a background color and leaving the foreground untouched
    (the original approach here) keeps whatever text color the environment
    was already using -- invisible when that happens to be light text (a
    dark theme) under a light highlight background, which is exactly what
    was reported. The fix the Qt docs point at for "what are this widget's
    actual colors" is QWidget.palette()
    (https://doc.qt.io/qt-6/qpalette.html) -- reading the editor's own
    QPalette.Base color and picking a contrasting pair from that, rather
    than assuming either a light or a dark theme ahead of time.
    """
    base = edit.palette().color(QPalette.ColorRole.Base)
    # Perceived brightness (ITU-R BT.601 luma weights) of the editor's own
    # background -- a generic light/dark test, not tied to one theme.
    brightness = (base.red() * 299 + base.green() * 587 + base.blue() * 114) / 1000
    fmt = QTextCharFormat()
    if brightness < 128:
        fmt.setBackground(QColor(110, 40, 40))     # dark theme: muted dark red
        fmt.setForeground(QColor(255, 225, 225))   # ... with light text
    else:
        fmt.setBackground(QColor(255, 205, 205))   # light theme: light red
        fmt.setForeground(QColor(70, 0, 0))        # ... with dark text
    return fmt


def _line_selections(edit: QPlainTextEdit, fmt: QTextCharFormat,
                      line_start: int, line_end: int) -> list:
    """ExtraSelections covering lines [line_start, line_end) of edit's document.

    Each selection spans the whole text block (one log line), not just the
    part of it that fits on one screen line: ``LineUnderCursor`` stops at
    the wrap boundary, so a long differing line was only shaded up to its
    first wrap. ``FullWidthSelection`` additionally extends the shading to
    the pane's full width, the way tkdiff/meld highlight a whole row.
    """
    selections = []
    doc = edit.document()
    for line_no in range(line_start, line_end):
        block = doc.findBlockByNumber(line_no)
        if not block.isValid():
            continue
        cursor = QTextCursor(block)
        cursor.movePosition(QTextCursor.MoveOperation.EndOfBlock,
                            QTextCursor.MoveMode.KeepAnchor)
        line_fmt = QTextCharFormat(fmt)
        line_fmt.setProperty(QTextFormat.Property.FullWidthSelection, True)
        selection = QTextEdit.ExtraSelection()
        selection.cursor = cursor
        selection.format = line_fmt
        selections.append(selection)
    return selections


def highlight_differences(ref_edit: QPlainTextEdit, dut_edit: QPlainTextEdit,
                           ref_text: str, dut_text: str) -> None:
    """Shade the lines that differ between ref_text and dut_text in each pane.

    The point of showing REF and DUT side by side instead of just the
    unified diff is to let a reviewer see the differing lines in their full
    context -- but a wall of identical text with the one differing line
    buried in it defeats that unless the differing lines are actually
    visually distinct, the way tkdiff/meld do it. SequenceMatcher's opcodes
    give exactly the line ranges that changed on each side.
    """
    ref_lines = ref_text.splitlines()
    dut_lines = dut_text.splitlines()
    matcher = difflib.SequenceMatcher(None, ref_lines, dut_lines, autojunk=False)

    # Each pane gets its own format, computed from its own palette -- in
    # practice the two should match, but nothing here assumes they must.
    ref_fmt = _diff_format(ref_edit)
    dut_fmt = _diff_format(dut_edit)

    ref_selections: list = []
    dut_selections: list = []
    for tag, i1, i2, j1, j2 in matcher.get_opcodes():
        if tag == "equal":
            continue
        ref_selections.extend(_line_selections(ref_edit, ref_fmt, i1, i2))
        dut_selections.extend(_line_selections(dut_edit, dut_fmt, j1, j2))

    ref_edit.setExtraSelections(ref_selections)
    dut_edit.setExtraSelections(dut_selections)


class AiAssessmentCard(QFrame):
    """A compact, theme-safe display of the AI's first-pass verdict.

    Deliberately not the obvious "one QLabel with two lines of text"
    approach -- that read as crowded, with no visual separation between a
    short, structured fact (verdict + confidence) and a longer free-text
    one (the reasoning). Two rows instead: a compact strip for the
    verdict/confidence, and the reasoning spanning the full width below it.

    Every color rule here is palette()-relative (``palette(mid)``,
    ``palette(button)``, ``palette(button-text)``) rather than a hardcoded
    value, and the "no verdict yet" state is rendered by disabling the
    whole card so Qt's own Disabled color group handles the muted look --
    both specifically to not repeat the white-on-white contrast bug a
    hardcoded color caused earlier in this same file (see _diff_format).
    """

    def __init__(self) -> None:
        super().__init__()
        self.setObjectName("aiAssessmentCard")
        self.setFrameShape(QFrame.Shape.NoFrame)
        self.setStyleSheet(
            "QFrame#aiAssessmentCard {"
            "  border-top: 1px solid palette(mid);"
            "  border-bottom: 1px solid palette(mid);"
            "}"
        )
        # However long the reasoning text gets, this section never grows
        # past what it needs -- the REF/DUT panes are what should claim
        # any extra vertical space the window has to offer.
        self.setSizePolicy(QSizePolicy.Policy.Preferred, QSizePolicy.Policy.Maximum)

        outer = QVBoxLayout(self)
        outer.setContentsMargins(8, 6, 8, 6)
        outer.setSpacing(2)

        row1 = QHBoxLayout()
        row1.setSpacing(8)

        title = QLabel("AI assessment")
        title_font = title.font()
        title_font.setBold(True)
        title.setFont(title_font)

        self.verdict_badge = QLabel()
        badge_font = self.verdict_badge.font()
        badge_font.setBold(True)
        self.verdict_badge.setFont(badge_font)
        self.verdict_badge.setStyleSheet(
            "background-color: palette(button);"
            "color: palette(button-text);"
            "border-radius: 4px; padding: 1px 6px;"
        )

        self.confidence_label = QLabel()
        confidence_font = self.confidence_label.font()
        confidence_font.setPointSize(max(confidence_font.pointSize() - 1, 1))
        self.confidence_label.setFont(confidence_font)
        self.confidence_label.setEnabled(False)  # muted via the Disabled palette group

        row1.addWidget(title)
        row1.addWidget(self.verdict_badge)
        row1.addWidget(self.confidence_label)
        row1.addStretch(1)
        outer.addLayout(row1)

        self.reasoning_label = QLabel()
        self.reasoning_label.setWordWrap(True)
        self.reasoning_label.setTextInteractionFlags(Qt.TextInteractionFlag.TextSelectableByMouse)
        self.reasoning_label.setSizePolicy(
            QSizePolicy.Policy.Expanding, QSizePolicy.Policy.Preferred)
        outer.addWidget(self.reasoning_label)

    def set_assessment(self, verdict: str | None, confidence: float | None,
                        reasoning: str | None) -> None:
        if verdict is None:
            self.setEnabled(False)  # the whole card renders muted, via the Disabled group
            self.verdict_badge.hide()
            self.confidence_label.hide()
            self.reasoning_label.setText("(no AI first-pass verdict recorded for this example)")
            self.reasoning_label.setToolTip("")
            return

        self.setEnabled(True)
        self.verdict_badge.show()
        self.confidence_label.show()
        self.verdict_badge.setText(verdict.upper())
        self.confidence_label.setText(
            f"{confidence:.0%} confidence" if confidence is not None else "")

        text = reasoning or ""
        self.reasoning_label.setText(text)
        # Capped height rather than letting a long reasoning sentence push
        # the REF/DUT panes down; the full text is still one hover away.
        line_height = self.reasoning_label.fontMetrics().lineSpacing()
        self.reasoning_label.setMaximumHeight(line_height * 3 + 4)
        self.reasoning_label.setToolTip(text)


class ReviewWindow(QMainWindow):
    def __init__(self, examples_path: str, reviewer: str, root: str) -> None:
        super().__init__()
        self.examples_path = examples_path
        self.root = root
        self.setWindowTitle("GNAT toolchain update -- review")
        self.resize(1600, 950)

        data = load_yaml(examples_path, default={"examples": []})
        self.examples: list[dict] = data["examples"]

        # A QSplitter (rather than a plain QHBoxLayout) so the boundary
        # between the list and the detail pane has an actual draggable
        # handle -- a layout stretch factor alone resizes both panes when
        # the window resizes, but gives no way to adjust the split by hand.
        outer_split = QSplitter(Qt.Orientation.Horizontal)
        self.setCentralWidget(outer_split)

        # Left: the list of examples still waiting on a decision.
        self.list_widget = QListWidget()
        self.list_widget.currentRowChanged.connect(self._on_select)
        outer_split.addWidget(self.list_widget)

        # Right: detail + decision form for whichever example is selected.
        right_container = QWidget()
        right = QVBoxLayout(right_container)
        outer_split.addWidget(right_container)

        outer_split.setStretchFactor(0, 1)
        outer_split.setStretchFactor(1, 3)
        outer_split.setSizes([350, 1250])

        # Project name and file location get their own lines -- one label
        # trying to hold both read as a wall of text, and the location is
        # secondary information, not something that needs the same weight
        # as the name.
        self.project_name_label = QLabel()
        self.project_name_label.setStyleSheet("font-weight: bold; font-size: 14px;")
        self.project_name_label.setWordWrap(True)
        right.addWidget(self.project_name_label)

        self.project_path_label = QLabel()
        # A couple of points smaller, and muted via the Disabled palette
        # group (see AiAssessmentCard's own note on why: it's the
        # theme-safe way to get a secondary/muted look without picking a
        # color by hand).
        path_font = self.project_path_label.font()
        path_font.setPointSize(max(path_font.pointSize() - 1, 1))
        self.project_path_label.setFont(path_font)
        self.project_path_label.setEnabled(False)
        # Without word-wrap, a QLabel's minimum size hint is wide enough to
        # fit its entire text on one line -- and this label's text is a
        # full file path, whose length varies from one example to the
        # next. That varying minimum is what was pushing the splitter's
        # boundary around on every selection change, not a splitter bug.
        self.project_path_label.setWordWrap(True)
        right.addWidget(self.project_path_label)

        self.ai_card = AiAssessmentCard()
        right.addWidget(self.ai_card)

        self.instructions = QTextEdit()
        self.instructions.setReadOnly(True)
        self.instructions.setMaximumHeight(220)
        right.addWidget(self.instructions)

        mono = QFont("Monospace")
        mono.setStyleHint(QFont.StyleHint.TypeWriter)

        logs_split = QSplitter(Qt.Orientation.Horizontal)
        ref_box = QVBoxLayout()
        ref_container = QWidget()
        ref_container.setLayout(ref_box)
        ref_box.addWidget(QLabel("REF"))
        self.ref_text = QPlainTextEdit()
        self.ref_text.setReadOnly(True)
        self.ref_text.setFont(mono)
        ref_box.addWidget(self.ref_text)
        logs_split.addWidget(ref_container)

        dut_box = QVBoxLayout()
        dut_container = QWidget()
        dut_container.setLayout(dut_box)
        dut_box.addWidget(QLabel("DUT"))
        self.dut_text = QPlainTextEdit()
        self.dut_text.setReadOnly(True)
        self.dut_text.setFont(mono)
        dut_box.addWidget(self.dut_text)
        logs_split.addWidget(dut_container)

        right.addWidget(logs_split, 1)

        form = QHBoxLayout()
        form.addWidget(QLabel("Reviewer:"))
        self.reviewer_field = QLineEdit(reviewer)
        form.addWidget(self.reviewer_field)
        form.addWidget(QLabel("Decision:"))
        self.decision_box = QComboBox()
        for d in DECISIONS:
            self.decision_box.addItem(DECISION_LABELS[d], d)
        form.addWidget(self.decision_box, 1)
        right.addLayout(form)

        right.addWidget(QLabel("Reasoning / note (recorded with the decision):"))
        self.note_field = QTextEdit()
        self.note_field.setMaximumHeight(80)
        right.addWidget(self.note_field)

        buttons = QHBoxLayout()
        self.submit_button = QPushButton("Submit decision")
        self.submit_button.clicked.connect(self._on_submit_or_close)
        buttons.addWidget(self.submit_button)
        self.skip_button = QPushButton("Skip for now")
        self.skip_button.clicked.connect(self._on_skip)
        buttons.addWidget(self.skip_button)
        right.addLayout(buttons)

        self.status_label = QLabel()
        right.addWidget(self.status_label)

        self._refresh_list()

    def _pending(self) -> list[dict]:
        return pending_examples(self.examples)

    def _refresh_list(self) -> None:
        pending = self._pending()
        self.list_widget.clear()
        for e in pending:
            # project *and* file:line -- two blocks of one project are
            # separate examples and must be tellable apart in the list.
            self.list_widget.addItem(example_label(e))
        self.status_label.setText(f"{len(pending)} example(s) pending review.")
        bold_font = self.submit_button.font()
        if pending:
            self.submit_button.setText("Submit decision")
            # setDefault, not a hardcoded color: the native "this is the
            # primary action" treatment already adapts to whatever theme
            # Qt detects (see _diff_format's own note on the same point),
            # rather than risking another theme-specific contrast problem.
            self.submit_button.setDefault(False)
            bold_font.setBold(False)
            self.submit_button.setFont(bold_font)
            self.skip_button.setVisible(True)
            self.list_widget.setCurrentRow(0)
        else:
            # Nothing left to decide -- the button that submitted decisions
            # becomes the way to close the window, and "skip" no longer
            # means anything, so it disappears rather than sitting there
            # disabled.
            self.submit_button.setText("Close now")
            self.submit_button.setDefault(True)
            bold_font.setBold(True)
            self.submit_button.setFont(bold_font)
            self.skip_button.setVisible(False)
            self._clear_detail()

    def _clear_detail(self) -> None:
        self.project_name_label.setText("Nothing pending")
        self.project_path_label.setText(
            "Every example has been reviewed. Click \"Close now\" when you're ready."
        )
        self.ai_card.set_assessment(None, None, None)
        self.instructions.setPlainText("")
        self.ref_text.setPlainText("")
        self.dut_text.setPlainText("")
        self.ref_text.setExtraSelections([])
        self.dut_text.setExtraSelections([])

    def _current_example(self) -> dict | None:
        pending = self._pending()
        row = self.list_widget.currentRow()
        if 0 <= row < len(pending):
            return pending[row]
        return None

    def _on_select(self, _row: int) -> None:
        e = self._current_example()
        if e is None:
            self._clear_detail()
            return

        self.project_name_label.setText(e["project"])
        self.project_path_label.setText(
            f"{e.get('rst_file')}:{e.get('line')}\n{toolchain_summary(e)}"
            + (f"\n{change_summary(e)}" if change_summary(e) else ""))

        jr = e.get("judgment", {})
        self.ai_card.set_assessment(
            jr.get("ai_verdict"), jr.get("ai_confidence"), jr.get("ai_reasoning"))

        notes = []
        if e.get("expect_variable_output"):
            notes.append("NOTE: this block carries ada-run-expect-variable-output "
                         "(run output expected to vary).")
        prior = prior_investigation_note(e)
        if prior:
            notes.append(prior)
        fix = fix_summary(e)
        if fix:
            notes.append(fix)
        notes.append(jr.get("human_review", {}).get("instructions", ""))
        self.instructions.setPlainText("\n\n".join(notes))

        ref_parts = []
        dut_parts = []
        for stage, result in e.get("diffs", {}).items():
            if result.get("status") != "differs":
                continue
            ref_parts.append(f"=== {stage} ===\n" +
                              read_full_log(vm_path_to_host(result.get("ref_log"), self.root)))
            dut_parts.append(f"=== {stage} ===\n" +
                              read_full_log(vm_path_to_host(result.get("dut_log"), self.root)))
        ref_full = "\n\n".join(ref_parts) or "(no failed stage with a log to show)"
        dut_full = "\n\n".join(dut_parts) or "(no failed stage with a log to show)"
        self.ref_text.setPlainText(ref_full)
        self.dut_text.setPlainText(dut_full)
        highlight_differences(self.ref_text, self.dut_text, ref_full, dut_full)

        # Both decision inputs start fresh for every example. Leaving the
        # previous example's choice pre-selected made it one accidental
        # click away from being recorded against the next one. The choices
        # themselves depend on the example: "fixed" is only offered when a
        # fix was recorded for it.
        self.decision_box.clear()
        for d in decisions_for(e):
            self.decision_box.addItem(DECISION_LABELS[d], d)
        self.decision_box.setCurrentIndex(0)
        self.note_field.setPlainText("")

    def _on_submit_or_close(self) -> None:
        """The one button, doing whichever of its two jobs currently applies.

        Its own label says which: "Submit decision" while something is
        pending, "Close now" once nothing is -- see _refresh_list.
        """
        if not self._pending():
            self.close()
            return

        e = self._current_example()
        if e is None:
            return
        reviewer = self.reviewer_field.text().strip() or "unknown"
        decision = self.decision_box.currentData()
        note = self.note_field.toPlainText().strip()

        # The decision is applied to the in-memory record first and only
        # then written out. If the write fails, the record is put back the
        # way it was: otherwise the example would silently drop out of the
        # pending list in memory while the file still shows it pending,
        # the list rows would no longer line up with the GUI's own idea of
        # what is pending, and the next Submit would act on an example the
        # reviewer never looked at. Qt swallows exceptions raised in a
        # slot, so the failure is reported explicitly as well.
        saved_status = e.get("status")
        saved_review = dict(e["judgment"]["human_review"])
        record_review_decision(e, reviewer, decision, note)
        try:
            atomic_write_yaml(self.examples_path, {"examples": self.examples})
        except OSError as error:
            e["status"] = saved_status
            e["judgment"]["human_review"] = saved_review
            QMessageBox.critical(
                self, "Decision not saved",
                f"Could not write {self.examples_path}:\n{error}\n\n"
                f"The decision for {example_label(e)} was not recorded. Fix the "
                f"problem and submit it again.")
            return
        self._refresh_list()

    def _on_skip(self) -> None:
        pending = self._pending()
        row = self.list_widget.currentRow()
        if pending and row + 1 < len(pending):
            self.list_widget.setCurrentRow(row + 1)
        elif pending:
            self.list_widget.setCurrentRow(0)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--examples", required=True, help="examples.yaml to review")
    parser.add_argument("--reviewer", default=getpass.getuser(),
                         help="Name pre-filled as the reviewer")
    parser.add_argument("--repo-root", default=repo_root(__file__),
                         help="Repo root on this machine, for translating VM log "
                              "paths back to host paths (default: derived from this "
                              "script's own location)")
    args = parser.parse_args()

    if not os.path.isfile(args.examples):
        print(f"error: {args.examples} not found", file=sys.stderr)
        return 1

    app = QApplication(sys.argv)
    window = ReviewWindow(args.examples, args.reviewer, args.repo_root)
    window.show()
    return app.exec()


if __name__ == "__main__":
    raise SystemExit(main())
