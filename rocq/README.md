# OBJ3 in Rocq

A port of the OBJ3 interpreter to Rocq, made from the Lean 4 port in
`../lean` and equivalent to it: both print the same transcripts, rewrite
traces and certificate results. The interpreter is a pure Gallina function,
extracted to OCaml. The browser editor in `../web` still uses the Lean port;
its entry points are not ported.

## Building and running

Needs Rocq 9.1 with the standard library, OCaml and Zarith (all in the dev
container).

    make            # check the theories, extract, build _build/obj3
    make test       # tests inside Rocq, then all recorded transcripts
    _build/obj3 --prelude ../source/obj3/prelude/obj3sp.obj FILE.obj ...

Options are those of the Lean program: `--prelude PATH`, `--trace` (print
every rewrite step) and `--cert` (certify each reduction and check the
certificate).

## Layout

| Path | Contents |
|------|----------|
| `theories/Core` | terms, order-sorted signatures, matching modulo A/AC, the rewrite engine |
| `theories/Front` | lexer, mixfix parser, printer, built-ins, modules, views, commands |
| `theories/Cert` | certificate logic and checker with its soundness proof (`Logic.v`), export from engine steps (`Export.v`) |
| `theories/Extract.v` | extraction directives |
| `bin/main.ml` | command line: arguments, files, printing |
| `tests` | see below |

The files follow the Lean ones name by name, except that Lean's
`Front/Top.lean` and `Front/Commands.lean` do their own input and output,
while here `run_command` maps a state to a state and collects the output.

## Differences from the Lean code

Results are the same; these are differences in how they are computed.

* **Matching is total.** Lean's matcher is a block of `partial` functions;
  here it is structurally recursive and needs no fuel (`Core/Match.v`). It
  tries matches in the same order.
* **Fuel** is used where termination is not known: the normalizer and nested
  module expressions. The program passes `max_int`; running out is an error
  message, not a wrong result. The parser computes the fuel it needs from
  the number of tokens.
* **Floats** are the standard library's `SpecFloat`, computed in Rocq. Only
  `exp`, `log`, `sin`, `cos` and `atan` are supplied by the OCaml program.
* **No hash tables.** Finite maps are the standard library's AVL trees.

## What is proven, and what is trusted

* `Cert.Logic.check_sound`: a certificate the checker accepts denotes a
  derivation of `start = result` in equational logic modulo associativity
  and commutativity, from the module's equations and the certificate's
  trusted equations. It uses no axioms.
* `eqv_refl` and `eqAC_refl`: the equality tests are reflexive. This is what
  makes it safe to extract `phys_eq` to pointer equality.

Nothing is proven yet about the matcher, engine or front end. The limits of
certificates are those of the Lean port (see `../lean/README.md`): sorts are
erased, and results of built-in operations are trusted.

The extracted program also relies on the directives in `Extract.v`: strings
as OCaml strings, `N` and `Z` as Zarith integers, and `nat` as `int`. In the
interpreter `nat` is only used for ids, positions, precedences and fuel.

## Tests

* `tests/Smoke.v` runs a small OBJ program through the whole interpreter
  inside Rocq; `tests/CertExample.v` checks a certificate and a forged one.
* `tests/run.sh` compares the program with `tests/expected`, transcripts
  recorded from the Lean port: every file in `../source/examples`, and
  `tests/extra`, which reaches what the examples do not (floats, rationals,
  errors, views, open modules, nested files).

To record transcripts again after a change to the Lean port, run its binary
the same way: `OBJ3=PATH/TO/lean/obj3 tests/run.sh` leaves its output in
`tests/out`.
