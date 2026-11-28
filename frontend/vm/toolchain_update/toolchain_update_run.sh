#!/bin/bash
#
# Run the full code-example test suite under whatever toolchain is currently
# selected, and move its output into this run's directory.
#
# This is deliberately thin: it does not unpin examples or change
# toolchain.ini itself (toolchain_update_unpin.py and
# toolchain_update_set_default.py are separate, explicit RUNBOOK.md steps)
# -- it only runs the one `make` invocation the project already uses to
# build/prove/run every code example, and files its output away where the
# rest of the toolchain-update tooling expects to find it.
#
# Before `make` it runs toolchain_update_preflight.py, which refuses to
# continue unless the compiler actually found on PATH is the one
# toolchain.ini names -- the one failure mode a comparison cannot survive.
#
# `make` runs with `-k`: every course target is a separate prerequisite,
# and without `-k` the first course with a failing example stops the whole
# suite, so the courses after it would simply be missing from the output.
# A failing example is the expected outcome of a DUT run, not an error of
# this script, so make's exit status is recorded (in <kind>.run.yaml) rather
# than acted on, and the output is always moved into the run directory.
#
# The `make` invocation otherwise reproduces the command used for the last
# real GNAT toolchain update (2025-06-08). HIDDEN_CONTENTS="" disables the
# per-file hidden list, so individually hidden chapters inside published
# books are exercised too (test_all_content already covers hidden courses).
# HIDDEN_BOOKS="" is kept for fidelity with that command; the test targets
# don't read it. Note that `cleanall` removes the whole dist/ directory,
# including any local website build.
#
# Usage:
#   toolchain_update_run.sh {ref|dut} --run-dir <dir>
#
# Must be run on a VM that has the toolchain currently selected in
# toolchain.ini actually installed under /opt/ada (see
# vm_cache_gnat_install.sh) and its default symlinks pointing at it (see
# toolchain_update_set_default.py).

set -eu
set -o pipefail

here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
repo=$(cd "${here}/../../.." && pwd)
frontend="${repo}/frontend"
toolchain_ini="${repo}/frontend/python/rst_code_example_pipeline/src/rst_code_example_pipeline/data/toolchain.ini"

usage () {
  sed -n '3,38p' "${BASH_SOURCE[0]}" | sed 's/^# \{0,1\}//'
  exit "${1:-1}"
}

kind="${1:-}"
run_dir=""

case "${kind}" in
  -h|--help) usage 0 ;;
esac

shift || true
while [ $# -gt 0 ]; do
  case "$1" in
    --run-dir) run_dir="$2"; shift 2 ;;
    -h|--help) usage 0 ;;
    *) echo "error: unknown argument '$1'" >&2; usage 1 ;;
  esac
done

case "${kind}" in
  ref|dut) ;;
  *) echo "error: first argument must be 'ref' or 'dut'" >&2; usage 1 ;;
esac

if [ -z "${run_dir}" ]; then
  echo "error: --run-dir is required" >&2
  usage 1
fi

mkdir -p "${run_dir}"
run_dir=$(cd "${run_dir}" && pwd)

echo "=== toolchain_update_run.sh ${kind} ==="
echo "Checking the active toolchain against ${toolchain_ini}:"
python3 "${here}/toolchain_update_preflight.py" \
  --toolchain-ini "${toolchain_ini}" \
  --out "${run_dir}/${kind}.toolchain.yaml"

log_file="${run_dir}/${kind}.make.log"
echo "Running make (log: ${log_file}) ..."
started=$(date -u +%Y-%m-%dT%H:%M:%SZ)
echo "${started}"

# make's own exit status is data here, not a reason to stop: a DUT run with
# regressions exits non-zero by design. Capture it and carry on.
# The test driver is a Python program writing to a pipe (tee), so its
# output would be block-buffered and the log would stay empty for minutes
# at a time; unbuffered output makes the log usable as a progress indicator.
export PYTHONUNBUFFERED=1
set +e
(
  cd "${frontend}" \
    && make -k HIDDEN_BOOKS="" HIDDEN_CONTENTS="" cleanall test_all_content
) 2>&1 | tee "${log_file}"
make_status=${PIPESTATUS[0]}
set -e

finished=$(date -u +%Y-%m-%dT%H:%M:%SZ)
echo "${finished}"
echo "make exited with status ${make_status}"

if [ ! -d "${frontend}/dist/test_output" ]; then
  echo "error: ${frontend}/dist/test_output does not exist -- make did not get as far" \
       "as running any example (see ${log_file})." >&2
  exit 1
fi

dest="${run_dir}/${kind}"
rm -rf "${dest}"
mv "${frontend}/dist/test_output" "${dest}"
echo "Moved ${frontend}/dist/test_output -> ${dest}"

TC_HERE="${here}" python3 - "${run_dir}" "${kind}" "${make_status}" "${started}" "${finished}" <<'PYEOF'
import os, sys
sys.path.insert(0, os.environ["TC_HERE"])
from _common import atomic_write_yaml, load_yaml
run_dir, kind, status, started, finished = sys.argv[1:6]
toolchain = load_yaml(os.path.join(run_dir, f"{kind}.toolchain.yaml"), default={})
atomic_write_yaml(os.path.join(run_dir, f"{kind}.run.yaml"), {
    "kind": kind,
    "started": started,
    "finished": finished,
    "make_exit_status": int(status),
    "output_dir": os.path.join(run_dir, kind),
    "toolchain": {tool: info.get("expected_version") for tool, info in toolchain.get("tools", {}).items()},
    "toolchain_detail": toolchain,
})
print(f"Wrote {os.path.join(run_dir, kind + '.run.yaml')}")
PYEOF

echo "${kind} run complete (make status ${make_status})."
