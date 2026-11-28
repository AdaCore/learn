#!/bin/bash
#
# Remove installed GNAT toolchains that toolchain.ini no longer lists.
#
# Run this only after toolchain_update_prune_ini.py has already removed the
# unneeded versions from toolchain.ini's [toolchains] -- this script trusts
# that file completely and never makes its own judgment about what is still
# needed.
#
# Before deleting anything it checks every removable version against the
# /opt/ada/{default,selected}/<tool> symlinks. A removable version that one
# of those still points at means toolchain.ini and the VM disagree (the
# default link was never re-pointed after [default_version] changed, or the
# .ini was edited by hand); the script then lists the conflicts and exits
# without removing anything, rather than deleting half the list and
# stopping at the first conflict. toolchain_update_set_default.py re-points
# the default links.
#
# Dry run by default, like vm_cache_gnat.sh clean. Pass --delete to actually
# remove anything.
#
# Usage:
#   toolchain_update_vm_cleanup.sh [--delete]
#
# Run on the VM whose /opt/ada this should operate on -- there is no host
# equivalent, unlike the download-cache scripts.

set -eu
set -o pipefail

here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
repo=$(cd "${here}/../../.." && pwd)
toolchain_ini="${repo}/frontend/python/rst_code_example_pipeline/src/rst_code_example_pipeline/data/toolchain.ini"
remove_script="${repo}/frontend/vm/vm_cache_gnat_remove.sh"

delete=false
[ "${1:-}" = "--delete" ] && delete=true

ini_get () {
  python3 - "${toolchain_ini}" "$1" "$2" <<'PYEOF'
import configparser, sys
config = configparser.ConfigParser()
config.read(sys.argv[1])
print(config[sys.argv[2]][sys.argv[3]].strip())
PYEOF
}

toolchain_root=$(ini_get toolchain_path root)
default_dir=$(ini_get toolchain_path default)
selected_dir=$(ini_get toolchain_path selected)

wanted_versions () {
  ini_get toolchains "$1" | tr -s ' '
}

installed_versions () {
  local tool=$1
  [ -d "${toolchain_root}/${tool}" ] || return 0
  # Dot-prefixed entries are vm_cache_gnat_install.sh's extraction
  # directories, not installed versions.
  find "${toolchain_root}/${tool}" -mindepth 1 -maxdepth 1 -type d \
    -not -name '.*' -printf '%f\n'
}

removable=()
for tool in gnat gnatprove gprbuild; do
  wanted=" $(wanted_versions "${tool}") "
  while IFS= read -r version; do
    [ -z "${version}" ] && continue
    if [[ "${wanted}" != *" ${version} "* ]]; then
      removable+=("${tool} ${version}")
    fi
  done < <(installed_versions "${tool}")
done

if [ ${#removable[@]} -eq 0 ]; then
  echo "Nothing to remove -- every installed version is still wanted by ${toolchain_ini}."
  exit 0
fi

# Conflict check first, over the whole list, before touching anything.
conflicts=()
for entry in "${removable[@]}"; do
  read -r tool version <<< "${entry}"
  target=$(readlink -f "${toolchain_root}/${tool}/${version}")
  for link in "${default_dir}/${tool}" "${selected_dir}/${tool}"; do
    if [ -L "${link}" ] && [ "$(readlink -f "${link}")" = "${target}" ]; then
      conflicts+=("${link} -> ${target}")
    fi
  done
done

if [ ${#conflicts[@]} -gt 0 ]; then
  echo "error: ${#conflicts[@]} removable version(s) are still selected by a symlink:" >&2
  for c in "${conflicts[@]}"; do
    echo "  ${c}" >&2
  done
  echo >&2
  echo "toolchain.ini's [default_version] and the VM's default links disagree. Re-point" >&2
  echo "the links with toolchain_update_set_default.py (or re-run provisioning), then" >&2
  echo "re-run this script. Nothing was removed." >&2
  exit 1
fi

if [ "${delete}" = true ]; then
  for entry in "${removable[@]}"; do
    read -r tool version <<< "${entry}"
    echo "removing ${tool} ${version}"
    bash "${remove_script}" "${tool}" "${version}"
  done
  echo "Removed ${#removable[@]} toolchain install(s)."
else
  echo "Would remove ${#removable[@]} toolchain install(s):"
  for entry in "${removable[@]}"; do
    echo "  ${entry}"
  done
  echo
  echo "This was a dry run. Re-run with --delete to remove them."
fi
