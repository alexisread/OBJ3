m=$1; f=/home/claude/build/c/$m.c; [ -s $f ] && exit 0
p=/home/claude/tc/lean/src/lean/$(echo $m|tr . /).lean
cd /home/claude/tc/lean/src/lean && lean -c $f.tmp $p >/tmp/genc.$m.log 2>&1 && mv $f.tmp $f && rm /tmp/genc.$m.log || echo FAIL $m
