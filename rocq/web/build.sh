#!/bin/sh
# Run from rocq/ after extraction.
set -eu
rev=24f48f7e3ac3b36e910ed13106cfac75be3cff29
mkdir -p _build/browser
cp bin/host.ml web/browser.ml _build/browser/
(
  cd _build
  for f in runtime.js runtime.wat; do
    test -f "$f" || curl -fsSL "https://raw.githubusercontent.com/janestreet/zarith_stubs_js/$rev/$f" -o "$f"
  done
  python3 - <<'PY'
from pathlib import Path
from hashlib import sha256
for f, expected in {
    "runtime.js":"62be27f9761d72638203d359bcc7acd84fbc8abffdf02422e770163ab27b4d9c",
    "runtime.wat":"188be088bf3969b299607ff47e18282518ff77f996fb8d7fb44708e3cb598abd"
}.items():
    if sha256(Path(f).read_bytes()).hexdigest() != expected:
        raise SystemExit("Unexpected checksum for " + f)
PY
  mkdir -p site
  cd browser
  # Limit browser trace memory without changing the CLI or reduction budget.
  python3 - <<'PY'
from pathlib import Path
src = Path("../../theories/Extract.v").read_text()
marker = 'Extraction "obj3_core.ml"'
assert src.count(marker) == 1
limit = 'Extract Constant Obj3.Core.Rewrite.record_max => "Big_int_Z.big_int_of_int 256".'
Path("WebExtract.v").write_text(src.replace(marker, limit + "\n" + marker))
PY
  rocq c -Q ../../theories Obj3 WebExtract.v
  ocamlc -w -a -I +zarith -no-check-prims zarith.cma obj3_core.mli obj3_core.ml host.ml browser.ml -o browser.byte
  cd ..
  wasm_of_ocaml runtime.js runtime.wat browser/browser.byte -o site/obj3.js
)
(cd ../web/editor && npm ci --no-audit --no-fund)
sh web/page.sh
