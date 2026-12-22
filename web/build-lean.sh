#!/bin/bash
# Build the live editor into web/dist.  See README.md for what it needs.
#
#   web/build.sh           build everything (about ten minutes the first time)
#   web/build.sh serve     build, then serve it at http://localhost:8000
set -euo pipefail
web=$(cd "$(dirname "$0")" && pwd)
root=$(dirname "$web")
work=${OBJ3_WEB_WORK:-$web/.work}
jobs=${JOBS:-$(getconf _NPROCESSORS_ONLN)}
for t in lake lean emcc npm python3 git; do
  command -v $t >/dev/null || { echo "missing: $t (see web/README.md)" >&2; exit 1; }
done
mkdir -p "$work"/{c,obj,include/lean} "$web"/dist/{engine,vendor}

echo "1/6 Lean port"
(cd "$root/lean" && lake build webtest)
version=$(sed 's/.*://' "$root/lean/lean-toolchain")   # for example v4.25.0
prefix=$(cd "$root/lean" && lean --print-prefix)

echo "2/6 Lean runtime sources ($version)"
if [ ! -e "$work/lean4/.patched" ]; then
  rm -rf "$work/lean4"
  git clone -q --depth 1 -b "$version" https://github.com/leanprover/lean4 "$work/lean4"
  git -C "$work/lean4" apply "$web/lean-runtime.patch"
  touch "$work/lean4/.patched"
fi
cp "$work"/lean4/src/include/lean/*.h "$prefix/include/lean/version.h" "$work/include/lean/"
printf '#pragma once\n#include <lean/version.h>\n#define LEAN_SMALL_ALLOCATOR\n#define LEAN_IS_STAGE0 0\n' > "$work/include/lean/config.h"
printf '#define LEAN_GITHASH "%s"\n' "$version" > "$work/include/githash.h"
cp "$web/uv_stub.h" "$work/include/uv.h"

export work prefix root web
flags="-fwasm-exceptions -DLEAN_EMSCRIPTEN -DNDEBUG -w -I$work/include"
export flags

echo "3/6 Core library, Lean to C"
core_c() {
  out="$work/c/$1.c"
  [ -s "$out" ] && return
  cd "$prefix/src/lean"
  "$prefix/bin/lean" -c "$out.tmp" "$(echo "$1" | tr . /).lean" > /dev/null && mv "$out.tmp" "$out"
}
export -f core_c
python3 "$web/modules.py" "$prefix/src/lean" "$root/lean" Obj3.Web | grep -v '^Obj3' > "$work/modules"
xargs -P "$jobs" -I{} bash -c 'core_c {}' < "$work/modules"

echo "4/6 C and C++ to WebAssembly"
compile() {   # SOURCE OBJECT FLAGS...
  s=$1; o=$2; shift 2
  [ "$o" -nt "$s" ] || emcc -c $flags "$@" "$s" -o "$o"
}
export -f compile
xargs -P "$jobs" -I{} bash -c 'compile "$work/c/{}.c" "$work/obj/{}.o" -Oz' < "$work/modules"
# The DNS and system parts of the runtime need libuv, which we do without.
(cd "$work/lean4/src" && ls runtime/*.cpp runtime/uv/*.cpp | grep -v -e uv/dns -e uv/system) |
  xargs -P "$jobs" -I{} bash -c 'compile "$work/lean4/src/{}" "$work/obj/$(echo {} | tr / _).o" -O2 -std=c++20 -I"$work/lean4/src"'
(cd "$root/lean/.lake/build/ir" && find Obj3 -name '*.c') |
  xargs -P "$jobs" -I{} bash -c 'compile "$root/lean/.lake/build/ir/{}" "$work/obj/$(echo {} | tr / .).o" -O2'
compile "$web/glue.c" "$work/obj/glue.o" -O2

echo "5/6 Link"
emcc -O2 -fwasm-exceptions "$work"/obj/*.o -o "$web/dist/engine/obj3.js" --no-entry \
  -sMODULARIZE=1 -sEXPORT_NAME=createObj3 -sENVIRONMENT=worker,node -sFILESYSTEM=0 \
  -sALLOW_MEMORY_GROWTH=1 -sINITIAL_MEMORY=64MB -sMAXIMUM_MEMORY=2GB -sSTACK_SIZE=32MB \
  -sEXPORTED_RUNTIME_METHODS=ccall -sERROR_ON_UNDEFINED_SYMBOLS=0 \
  -sEXPORTED_FUNCTIONS=_w_start,_w_init,_w_add,_w_source,_w_step,_malloc,_free 2>&1 |
  grep -v 'undefined symbol\|^$' || true
test -s "$web/dist/engine/obj3.wasm"

echo "6/6 Page"
(cd "$web/editor" && npm install --silent --no-audit --no-fund && npm run --silent build -- --outfile="$web/dist/vendor/codemirror.js")
python3 "$web/library.py" "$root/source" "$web/dist/library.json"
cp "$web"/site/* "$web/dist/"
echo "Built $web/dist"
if [ "${1:-}" = serve ]; then cd "$web/dist" && python3 -m http.server 8000; fi
