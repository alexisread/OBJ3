f=$1; o=/home/claude/build/rt/$(echo $f|tr / _).o
emcc -c -O2 -std=c++20 -fwasm-exceptions -DLEAN_EMSCRIPTEN -I/home/claude/build/inc -I/home/claude/tc/lean4src/src -w /home/claude/tc/lean4src/src/$f -o $o 2>/tmp/rt.$(echo $f|tr / _).log || { echo "FAIL $f"; grep error /tmp/rt.$(echo $f|tr / _).log | head -5; }
