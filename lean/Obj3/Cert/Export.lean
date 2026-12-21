/-
  Turning the rewrite engine's recorded steps into a certificate for the
  checker in `Obj3.Cert.Logic`.

  Sorts are erased and operators are named by their token name and
  arity, so overloads that share both are identified.  Steps made by
  built-in operations (arithmetic, `==`, retracts) become ground
  equations that the certificate lists as trusted.  A mistake here only
  makes `check` reject; it cannot make a wrong derivation pass.
-/
import Obj3.Core.Rewrite
import Obj3.Front.Print
import Obj3.Cert.Logic

namespace Obj3
open Cert

def opKey (c : Ctx) (o : OpId) : String :=
  let i := c.op o
  String.join i.name ++ "/" ++ toString i.arity.size

partial def toT (c : Ctx) : Term → T
  | .var x _ => .var x
  | .lit l _ => .app ("lit:" ++ showLit l) []
  | .app o args _ _ => .app (opKey c o) (args.toList.map (toT c))

def certSig (c : Ctx) : Sig := Id.run do
  let mut a : Std.HashSet String := {}
  let mut cm : Std.HashSet String := {}
  for o in c.mod.ops do
    let i := c.op o
    if i.assoc then a := a.insert (opKey c o)
    if i.comm then cm := cm.insert (opKey c o)
  return { assoc := fun k => a.contains k, comm := fun k => cm.contains k }

def trueT : T := .app "true/0" []

def ruleEqn (c : Ctx) (r : Rule) : Eqn :=
  let l := toT c r.lhs
  match r.rhs with
  | .term t =>
    { lhs := l, rhs := toT c t,
      conds := match r.cond with
        | some cd => [(toT c cd, trueT)]
        | none => [] }
  | .builtin _ => { lhs := l, rhs := l }

structure ExportState where
  trusted : Array Eqn := #[]

/-- Convert one sequence of engine steps starting at `start`.  The
    engine records the position of each step and the node it put there,
    so the certificate follows the engine's own term exactly. -/
def exportSeq (c : Ctx) (S : Sig) (E : Array Eqn) (facts : List (T × T))
    (start : T) (steps : Array Step) : StateT ExportState (Except String) (List CStep × T) := do
  let mut cur := start
  let mut out : Array CStep := #[]
  for st in steps do
    let (idx, σ) ← if st.builtin then do
        let s ← get
        set { s with trusted := s.trusted.push { lhs := toT c st.redex, rhs := toT c st.contractum } }
        pure (E.size + s.trusted.size, ([] : Cert.Subst))
      else pure (st.rule, st.subst.map (fun (x, t) => (x, toT c t)))
    let ext := !st.before.isEmpty || !st.after.isEmpty
    let comm := match st.redex with
      | .app o _ _ _ => (c.op o).comm
      | _ => false
    let (before, after) :=
      if !ext then ([], [])
      else if comm then ([], (st.before ++ st.after).toList.map (toT c))
      else (st.before.toList.map (toT c), st.after.toList.map (toT c))
    let cs : CStep := { rule := idx, σ, path := st.path, before, after,
                        conds := st.conds.toList, node := some (toT c st.node) }
    -- follow the engine; whether the step is right is for `check` to say
    cur := replaceAt cur cs.path (cs.node.getD (.var "?"))
    out := out.push cs
  return (out.toList, cur)

/-- Build a certificate for `start ⟶* result` from the engine state. -/
def exportCert (c : Ctx) (start result : Term) (rs : RState) : Except String (Sig × List Eqn × Cert) := do
  let S := certSig c
  let E := c.mod.rules.map (ruleEqn c)
  let facts := rs.conds.toList.map (fun cr => (toT c cr.start, toT c cr.result))
  let act : StateT ExportState (Except String) (List CondCert × List CStep) := do
    let mut conds : Array CondCert := #[]
    let mut i := 0
    for cr in rs.conds do
      let (sts, _) ← exportSeq c S E (facts.take i) (toT c cr.start) cr.steps
      conds := conds.push { lhs := toT c cr.start, rhs := toT c cr.result, steps := sts }
      i := i + 1
    let (main, fin) ← exportSeq c S E facts (toT c start) rs.steps
    if canon S fin != canon S (toT c result) then
      throw s!"replay ends at {keyOf (canon S fin)}, engine at {keyOf (canon S (toT c result))}"
    return (conds.toList, main)
  let ((conds, main), st) ← act.run {}
  return (S, E.toList, { trusted := st.trusted.toList, conds, start := toT c start,
                         result := toT c result, steps := main })

end Obj3
