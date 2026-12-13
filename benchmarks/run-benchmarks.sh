#!/usr/bin/env bash
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
root="$(dirname "$here")"
out="$here/lib"
mkdir -p "$out"

unit_paths=()
while IFS= read -r dir; do
  unit_paths+=("-Fu$dir")
done < <(find "$root/source" "$root/pascalutils/source" \
  "$root/libpasc-algorithms/source" -type d)

fpc -O3 -Mobjfpc -Sh ${FPCFLAGS:-} -FU"$out" -FE"$here" "${unit_paths[@]}" \
  -Fu"$root/unit-tests" "$here/libpascurl_benchmark.lpr" >"$out/build.log" 2>&1 || {
  cat "$out/build.log"
  exit 1
}

"$here/libpascurl_benchmark" "$@"
