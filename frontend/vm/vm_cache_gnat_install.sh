#!/bin/bash
#
# Fetch, verify, and install one GNAT-FSF-builds release.
#
# Extract into a temporary directory on the VM disk so installation can
# rename the result into place on the same filesystem.
#
# Usage: vm_cache_gnat_install.sh <tool> <version>
# Environment:
#   LEARN_VM_CACHE_GNAT       Shared download cache
#   LEARN_VM_TOOLCHAIN_ROOT   Install directory (default: /opt/ada)

set -eu
set -o pipefail

here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
fetch_impl="${here}/vm_cache_gnat_fetch.sh"

toolchain_root="${LEARN_VM_TOOLCHAIN_ROOT:-/opt/ada}"

usage () {
  sed -n '3,11p' "${BASH_SOURCE[0]}" | sed 's/^# \{0,1\}//'
  exit "${1:-1}"
}

[ $# -eq 2 ] || { echo "error: expected <tool> <version>" >&2; usage 1; }
tool=$1
ver=$2

dest="${toolchain_root}/${tool}/${ver}"
if [ -d "${dest}" ]; then
  echo "${tool} ${ver} is already installed at ${dest}"
  exit 0
fi

tarball=$(bash "${fetch_impl}" "${tool}" "${ver}")

mkdir -p "${toolchain_root}/${tool}"
# A dot-prefixed name, so a half-extracted tree is never mistaken for an
# installed version by anything that lists ${toolchain_root}/${tool}.
tmp=$(mktemp -d -p "${toolchain_root}/${tool}" ".${ver}.XXXXXX")
trap 'rm -rf "${tmp}"' EXIT
tar xzf "${tarball}" -C "${tmp}"
mv "${tmp}"/"${tool}"-* "${dest}"

echo "Installed ${tool} ${ver} at ${dest}"
