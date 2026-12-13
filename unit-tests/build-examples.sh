#!/usr/bin/env bash
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
root="$(dirname "$here")"
out="$here/lib/examples"
mkdir -p "$out"

unit_paths=()
while IFS= read -r dir; do
  unit_paths+=("-Fu$dir")
done < <(find "$root/source" "$root/pascalutils/source" \
  "$root/libpasc-algorithms/source" -type d)

status=0
for program in "$root"/examples/*/*.lpr; do
  if fpc -Mobjfpc -Sh ${FPCFLAGS:-} -FU"$out" -FE"$out" "${unit_paths[@]}" \
    "$program" >"$out/build.log" 2>&1; then
    echo "ok   $program"
  else
    echo "FAIL $program"
    cat "$out/build.log"
    status=1
  fi
done
exit $status
