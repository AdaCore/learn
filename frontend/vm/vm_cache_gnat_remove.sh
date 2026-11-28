#!/bin/bash
#
# Remove one installed GNAT toolchain from /opt/ada.
#
# The counterpart to vm_cache_gnat_install.sh. Unlike that script, this one
# has no Vagrantfile equivalent to extract from -- provisioning never
# removes a toolchain, only toolchain_update_vm_cleanup.sh does, once
# toolchain_update_prune_ini.py has already dropped the version from
# toolchain.ini's [toolchains].
#
# Refuses to remove a version that a /opt/ada/{default,selected}/<tool>
# symlink currently points at, since that would break whatever is relying
# on it right now -- toolchain_update_vm_cleanup.sh is expected to only ever
# ask for versions toolchain.ini no longer lists at all, but this check
# stays here too rather than trusting the caller exclusively.
#
# Usage:
#   vm_cache_gnat_remove.sh <tool> <version>
#
# Environment:
#   LEARN_VM_TOOLCHAIN_ROOT   where toolchains are installed
#                             (default: /opt/ada)

set -eu
set -o pipefail

toolchain_root="${LEARN_VM_TOOLCHAIN_ROOT:-/opt/ada}"

usage () {
  sed -n '3,20p' "${BASH_SOURCE[0]}" | sed 's/^# \{0,1\}//'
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
    echo "Re-point the link first: frontend/vm/toolchain_update/toolchain_update_set_default.py" >&2
    echo "sets [default_version] in toolchain.ini and the default links together; a" >&2
    echo "leftover 'selected' link is cleared by the next check run." >&2
    exit 1
  fi
done

if [ ! -d "${target}" ]; then
  echo "${tool} ${ver} is not installed at ${target} -- nothing to do."
  exit 0
fi

rm -rf "${target}"
echo "Removed ${tool} ${ver} (${target})"
