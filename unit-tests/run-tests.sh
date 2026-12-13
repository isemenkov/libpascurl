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

fpc -Mobjfpc -Sh -gl -gh ${FPCFLAGS:-} -FU"$out" -FE"$out" "${unit_paths[@]}" \
  "$here/libpascurl_testproject.lpr" >"$out/build.log" 2>&1 || {
  cat "$out/build.log"
  exit 1
}

cd "$here"
log="$out/run.log"
heap="$out/heap.log"
rm -f "$heap"
HEAPTRC="log=$heap" "$out/libpascurl_testproject" -a --format=plain "$@" \
  | tee "$log"

grep -q '^Number of errors:    0$' "$log"
grep -q '^Number of failures:  0$' "$log"

leaks="$(grep -m1 'unfreed memory blocks' "$heap" || true)"
if [ -n "$leaks" ] && ! grep -q '^0 unfreed memory blocks' "$heap"; then
  echo "heaptrc: $leaks (details: $heap)" >&2
  [ "${LEAK_CHECK:-0}" = "1" ] && exit 1
fi
exit 0
