#!/bin/bash
# Compare the extracted interpreter with recorded transcripts of the Lean
# port (tests/expected), byte for byte.
#
#   tests/run.sh             every example, and the programs in tests/extra
#   tests/run.sh FILTER      only those whose path contains FILTER
#
# The examples run plainly; the programs in tests/extra, written to reach
# what the examples do not, run with --trace and --cert.  OBJ3=PATH tests
# another binary, such as the Lean one.
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
export here root
export OBJ3=${OBJ3:-$here/../_build/obj3}
export OUT=$here/out

one() {
  suite=$1 file=$2
  case $suite in
    examples) dir=$root/source/examples flags= ;;
    extra) dir=$here/extra flags="--trace --cert" ;;
  esac
  name=$(echo "$file" | tr / _).txt
  mkdir -p "$OUT/$suite"
  cd "$dir/$(dirname "$file")" || exit 1
  timeout "${TIMEOUT:-120}" "$OBJ3" $flags --prelude "$root/source/obj3/prelude/obj3sp.obj" \
    "$(basename "$file")" > "$OUT/$suite/$name" 2>&1
  if cmp -s "$OUT/$suite/$name" "$here/expected/$suite/$name"
  then echo "ok    $suite/$file"
  else echo "FAIL  $suite/$file (diff tests/expected/$suite/$name tests/out/$suite/$name)"
  fi
}
export -f one

list() {
  (cd "$root/source/examples" && find . -name '*.obj' | sed 's|^\./|examples |')
  (cd "$here/extra" && ls ./*.obj | sed 's|^\./|extra |')
}
results=$(list | grep -- "${1:-.}" |
  xargs -P "$(nproc)" -L1 bash -c 'one "$0" "$1"' | sort)
echo "$results" | grep -v '^ok' || true
ok=$(echo "$results" | grep -c '^ok')
echo "$ok of $(echo "$results" | wc -l) transcripts identical"
! echo "$results" | grep -qv '^ok'
