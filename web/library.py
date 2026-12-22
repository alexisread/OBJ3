#!/usr/bin/env python3
"""Pack the prelude and the example files into library.json for the editor."""
import glob, json, os, sys

source, out = sys.argv[1:]
read = lambda p: open(os.path.join(source, p), encoding='utf-8').read()
records = [{'name': 'prelude', 'text': read('obj3/prelude/obj3sp.obj')},
           {'name': 'welcome', 'text': read('examples/welcome.obj')}]
for folder in ('design', 'tree', 'lib', 'proofs', 'large'):
    for f in sorted(glob.glob(os.path.join(source, 'examples', folder, '*.obj'))):
        name = f'{folder}/{os.path.basename(f)[:-4]}'
        records.append({'name': name, 'text': read(f'examples/{name}.obj')})
with open(out, 'w', encoding='utf-8') as h:
    h.write('[\n' + ',\n'.join(json.dumps(r, ensure_ascii=False) for r in records) + '\n]\n')
