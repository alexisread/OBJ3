#!/usr/bin/env python3
"""List the modules that a Lean module imports, directly or not.

    modules.py LEAN_SRC PORT_SRC MODULE...
"""
import os, re, sys

lean_src, port_src, *roots = sys.argv[1:]
seen, order = set(), []

def path(m):
    base = port_src if m.split('.')[0] == 'Obj3' else lean_src
    return os.path.join(base, m.replace('.', '/') + '.lean')

def visit(m):
    if m in seen:
        return
    seen.add(m)
    s = open(path(m), encoding='utf-8').read()
    s = re.sub(r'/-.*?-/', '', s, flags=re.S)
    s = re.sub(r'--.*', '', s)
    imports = re.findall(r'^\s*(?:public\s+)?(?:meta\s+)?import\s+(?:all\s+)?([\w.]+)', s, flags=re.M)
    if not re.match(r'\s*(module\s+)?prelude\b', s):
        imports = ['Init'] + imports
    for i in imports:
        visit(i)
    order.append(m)

for r in roots:
    visit(r)
print('\n'.join(order))
