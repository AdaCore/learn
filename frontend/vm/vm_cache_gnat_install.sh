#!/bin/bash
#
# Install one GNAT-FSF-builds toolchain tarball into /opt/ada.
#
# Fetches (and verifies) the tarball via vm_cache_gnat_fetch.sh, then
# extracts it on the VM's own disk, never onto the shared cache folder --
# vboxsf mounts are slow for many small files and extracting there would
# also leave compiler binaries, ownership and permissions subject to the
# host filesystem's quirks rather than the guest's.
#
# The extraction happens in a temporary directory right next to the final
# install directory, not under /tmp: on the VMs /tmp is a small tmpfs with
# a per-user quota, which a gnatprove release (well over 1 GB unpacked)
# does not fit into, and a sibling directory also makes the final move a
# rename on one filesystem rather than a copy. The temporary directory is
# removed again whether the extraction succeeds or fails, so a failed run
# leaves nothing behind.
#
# This logic used to be duplicated identically inside both the `$frontend`
# and `$epub` Vagrantfile provisioning blocks; it is extracted here so the
# Vagrantfile and the toolchain-update tooling (which needs to install a
# candidate toolchain before testing it, outside of a full `vagrant
# provision`) share one copy.
#
# Usage:
#   vm_cache_gnat_install.sh <tool> <version>
#
# Environment:
#   LEARN_VM_CACHE_GNAT       cache directory, passed through to the fetch
#                             script (see vm_cache_gnat_fetch.sh)
#   LEARN_VM_TOOLCHAIN_ROOT   where toolchains are installed
#                             (default: /opt/ada)

set -eu
set -o pipefail

here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
fetch_impl="${here}/vm_cache_gnat_fetch.sh"

toolchain_root="${LEARN_VM_TOOLCHAIN_ROOT:-/opt/ada}"

usage () {
  sed -n '3,20p' "${BASH_SOURCE[0]}" | sed 's/^# \{0,1\}//'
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
