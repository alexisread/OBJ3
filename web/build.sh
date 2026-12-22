#!/bin/bash
set -euo pipefail
web=$(cd "$(dirname "$0")" && pwd)
cd "$web"
# Publish only a tested site. The original Lean build is in build-lean.sh.
make -C ../rocq wasm-test
site=../rocq/_build/site
for file in index.html app.js worker.js obj3.js library.json vendor/codemirror.js; do
  test -s "$site/$file"
done
grep -q 'data-engine="rocq"' "$site/index.html"
test -n "$(find "$site/obj3.assets" -name '*.wasm' -size +0c -print -quit)"
rm -rf dist
cp -R "$site" dist
touch dist/.nojekyll
if [[ ${1:-} == serve ]]; then
  exec python3 -m http.server 8000 --directory dist
fi
