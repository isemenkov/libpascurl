#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "${BASH_SOURCE[0]}")/.."
out="unit-tests/lib/examples"
mkdir -p "$out"

unit_paths=()
while IFS= read -r dir; do
  unit_paths+=("-Fu$dir")
done < <(find source pascalutils/source libpasc-algorithms/source -type d)

status=0
for program in examples/*/*.lpr; do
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
