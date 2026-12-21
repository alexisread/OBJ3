# OBJ3 in Lean 4

A port of the OBJ3 interpreter to Lean 4, kept beside the original Lisp
sources (which are unchanged).  It is work in progress: it reads the
original prelude and most of the examples, and gives the same reduction
results as the Lisp system for most of them.

## Building and running

Needs the toolchain in `lean-toolchain` (Lean 4.25.0, no Mathlib).

    cd lean
    lake build
    .lake/build/bin/obj3 FILE.obj ...

Options:

* `--prelude PATH` – the prelude to load (default
  `../source/obj3/prelude/obj3sp.obj`, the original file).
* `--trace` – print every rewrite step.
* `--cert` – after each reduction, build a certificate from the recorded
  steps and run the proven checker on it (see below).

## Layout

| Directory | Contents |
|-----------|----------|
| `Obj3/Core` | terms, order-sorted signatures, matching modulo A/AC, rewriting with OBJ3's strategies and identity completion |
| `Obj3/Front` | lexer, mixfix parser (all-parses algorithm of the Lisp code), printer, built-ins, modules, parameterized modules, views, renaming, top-level commands |
| `Obj3/Cert` | certificate logic and checker with its soundness proof (`Logic.lean`), and the export from engine steps (`Export.lean`) |
| `Obj3/Web.lean` | entry points for the browser editor in `../web` |
| `tests` | regression harness against the Lisp transcripts, certificate run, a small certificate example |

## Regression against the Lisp system

`tests/compare.py ORACLE_DIR` runs every example and compares each
`reduce` with the Lisp transcript made by `tests/run-examples.sh` at the
top of the repository.  The aim is the same results, not byte-identical
transcripts: white space is ignored, and results that differ only in the
order of arguments of associative-commutative operators are counted
separately.

Current state (374 reductions in the Lisp transcripts):

* 225 agree: 131 with the same rewrite count, 85 with another count,
  9 equal up to the order of AC arguments
* 7 differ
* 142 are missing, mostly in `tp.obj` (needs `apply`/`start`), `iobj.obj`,
  `large/cat.obj` and `large/unify.obj` (module-expression features not
  yet handled)

## Certificates

The engine can record each rewrite step (equation, substitution,
position, the conditions it relied on).  `Obj3/Cert/Export.lean` turns
the record into a certificate, and `Obj3.Cert.check` replays it.
`Obj3.Cert.check_sound` proves in Lean that an accepted certificate
denotes a derivation of `start = result` in equational logic modulo
associativity and commutativity, from the module's equations plus the
certificate's trusted equations.  The proof uses no `sorry` and only
Lean's standard axioms (`propext`, `Classical.choice`, `Quot.sound`).

`tests/certs.sh` runs every example with `--cert`; all 234 reductions
that finish produce a certificate that checks.

Limits of what is checked today:

* Sorts are erased, and operators are identified by name and arity, so
  the derivation is in the unsorted theory.
* Results of built-in operations (arithmetic, `==`, retracts) are taken
  as trusted ground equations rather than checked.
* The module's equations are taken as given, including the identity
  completions OBJ3 adds.
