#!/bin/bash
#
# Remove one installed GNAT toolchain.
#
# Refuse removal while a default or selected symlink points at the version.
#
# Usage: vm_cache_gnat_remove.sh <tool> <version>
# Environment:
#   LEARN_VM_TOOLCHAIN_ROOT   Install directory (default: /opt/ada)

set -eu
set -o pipefail

toolchain_root="${LEARN_VM_TOOLCHAIN_ROOT:-/opt/ada}"

usage () {
  sed -n '3,9p' "${BASH_SOURCE[0]}" | sed 's/^# \{0,1\}//'
  exit "${1:-1}"
}

[ $# -eq 2 ] || { echo "error: expected <tool> <version>" >&2; usage 1; }
tool=$1
ver=$2

target="${toolchain_root}/${tool}/${ver}"

for link_kind in default selected; do
  link="${toolchain_root}/${link_kind}/${tool}"
  if [ -L "${link}" ] && [ "$(readlink -f "${link}")" = "$(readlink -f "${target}" 2>/dev/null || true)" ]; then
    echo "error: ${link} currently points at ${target} -- refusing to remove it." >&2
    echo "Update the conflicting link before retrying." >&2
    exit 1
  fi
done

if [ ! -d "${target}" ]; then
  echo "${tool} ${ver} is not installed at ${target} -- nothing to do."
  exit 0
fi

rm -rf "${target}"
echo "Removed ${tool} ${ver} (${target})"
