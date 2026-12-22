# OBJ3 live editor

Run `web/build.sh` to compile and test the Rocq interpreter and stage
the static site in `web/dist`. Run `web/build.sh serve` to serve it locally
at http://localhost:8000. See [Rocq build requirements](../rocq/README.md#browser-build).
The worker runs the extracted interpreter locally using Wasm GC. Edits
rerun the document from the prelude. The browser records up to 256 steps
per trace, displays up to 100, and skips certification on overflow.

Pushes to `live-editor` trigger the build. The Pages workflow on `master` publishes the successful build artifact. The regression test
compares result lines with the recorded examples before upload.

## Optional Lean build

The following notes apply only to `web/build-lean.sh`. It also writes
`web/dist`, so run the default build again before publishing Rocq.

A browser editor for OBJ3 with live output beside the code, in the style of
Lean's infoview. It runs the Lean 4 port in `../lean`, compiled to
WebAssembly, so nothing is sent to a server.

- Results appear next to each `reduce` as you type. The state after every
  command is kept, so only the commands from the edit onward run again.
- The pane shows the result, its sort, the rewrite steps with their
  equations and bindings, and a module's signature. Trees built from `△`
  are drawn.
- Derivations of up to 2000 steps are turned into a certificate and checked
  with `Obj3.Cert.check`. Results of built-in operations and stored `memo`
  values are taken as trusted equations.
- `source/examples/tree` holds five lessons on Tree Calculus, after Barry
  Jay's *Reflective Programs in Tree Calculus*.

### Building Lean

    web/build-lean.sh          # writes web/dist
    web/build-lean.sh serve    # and serves it at http://localhost:8000

`web/dist` is a static site and can be hosted anywhere. It needs:

- Lean, at the version in `lean/lean-toolchain` (install with elan)
- Emscripten 4.0.9 or near it, with its own matching Binaryen
- Node with npm, Python 3, git

The first build compiles the parts of Lean's core library and runtime that
the port uses and takes about ten minutes. Later builds redo only what
changed. Intermediate files go to `web/.work`, or to `$OBJ3_WEB_WORK`.

## Files

| File | Contents |
|------|----------|
| `../lean/Obj3/Web.lean` | entry points: load a document, run the next command, return JSON |
| `glue.c` | C functions that JavaScript calls |
| `lean-runtime.patch`, `uv_stub.h` | small changes that let Lean's runtime build without libuv and threads |
| `modules.py` | lists the core modules to compile |
| `library.py` | packs the prelude and examples into `library.json` |
| `site/` | the page, its script and the worker that runs the interpreter |
| `editor/` | the CodeMirror 6 bundle |

## Not supported yet

`start`, `apply`, `show`, `set` and a few module-expression features. The
examples that need them are listed under "Partly supported" in the picker.
