#!/bin/bash
# Compile the Lean port's C output to WebAssembly and link it.
cd /home/claude/build; . ./env.sh; IR=../src/lean-branch/lean/.lake/build/ir/Obj3
for f in $(find $IR -name '*.c'); do n=$(echo ${f#$IR/} | tr / .); o=oobj/${n%.c}.o; [ $o -nt $f ] || { emcc -c -O2 -fwasm-exceptions -DLEAN_EMSCRIPTEN -DNDEBUG -Iinc -w $f -o $o || echo FAIL $n; }; done
bash link.sh
