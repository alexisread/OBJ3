#!/bin/sh
set -eu
# Run from rocq/
out=_build/site
mkdir -p "$out/vendor"
(cd ../web/editor && npm run --silent build -- --outfile=../../rocq/_build/site/vendor/codemirror.js)
python3 ../web/library.py ../source "$out/library.json"
cp ../web/site/app.js web/worker.js "$out/"
sed -e '/fonts.googleapis.com/d' -e 's/<body>/<body data-engine="rocq">/' -e 's/Lean 4/Rocq/g' -e 's/OBJ3 live editor/OBJ3 Rocq live editor/g' -e 's/>OBJ3<\//>OBJ3 · Rocq<\//' ../web/site/index.html > "$out/index.html"
