m=$1; s=/home/claude/build/c/$m.c; o=/home/claude/build/obj/$m.o
[ $o -nt $s ] && exit 0
emcc -c -Oz -fwasm-exceptions -DLEAN_EMSCRIPTEN -DNDEBUG -I/home/claude/build/inc -w $s -o $o 2>/tmp/cc.$m.log || { echo FAIL $m; head -5 /tmp/cc.$m.log; }
