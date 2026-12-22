# OBJ3
OBJ3-2.10 - OBJ3 and TRIM compiler update to compile under GCL 2.6.12

## Building on a modern system

OBJ3 builds with GCL 2.6.x and with SBCL 2.x (tested with GCL 2.6.14 and
SBCL 2.2.9 on Ubuntu 24.04, x86-64).

```sh
cd source/obj3
make gcl      # compiles with GCL, saves bin/obj3-gcl
make sbcl     # compiles with SBCL, saves bin/obj3-sbcl
make compare  # both, then runs every example on each and diffs the output
```

Run an example with `bin/obj3-sbcl` (or `bin/obj3-gcl`) and type
`in <file>` at the `OBJ>` prompt, or pass `-in <file>` on the command
line. Set the environment variable `OBJ3-QUIET` to skip the banner.

`tests/compare.sh [binA] [binB]` runs every `.obj` file under
`source/examples` with both binaries and reports which transcripts
differ (timing lines are ignored). Transcripts and diffs go to
`tests/out/`.

Notes on the port:

- The GCL-only C helpers (K&R `defCfun` code that cast pointers to
  `int`) are replaced with portable Lisp, except for a small ANSI C
  `filecol` used for line wrapping under GCL.
- Under SBCL, OBJ3 lives in package `OBJ3` (nickname `USER`), which
  shadows `SORT` (OBJ3 has a `sort` structure) and the set functions
  (`UNION` etc., so result order matches GCL). Built-in equations are
  compiled to real functions with their source kept for printing.
- Under SBCL a Lisp error prints `Lisp error: ...` and returns to the
  `OBJ>` prompt; set `OBJ3_DEBUG` for a backtrace.
- TRIM is not covered by these changes.

## Live editor

`web/` holds a browser editor with live output, built on the Lean 4 port in
`lean/`. Run `web/build.sh serve`; see `web/README.md`.

## Rocq port

`rocq/` holds a port of the interpreter to Rocq, equivalent to the Lean one
in `lean/`, with a proven certificate checker. Run `make -C rocq`; see
`rocq/README.md`.
