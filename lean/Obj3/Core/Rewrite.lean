/-
  The rewrite engine: order-sorted conditional rewriting with operator
  evaluation strategies, modelled on `rew/rew.lsp` but functional.

  * `normalize` follows the operator's strategy (default: all arguments
    left to right, then the top, i.e. `(1 2 ... n 0)`); a `0` tries the
    rules at the top, and a successful rewrite renormalizes the result.
  * Rules of associative operators are applied with A or AC
    "extensions": the left side may match part of a flattened argument
    list (`rule$!apply_A_extensions`, `rule$!apply_AC_extension`).
  * Already-normal subterms carry a flag, so renormalizing the right side
    of a rule does not revisit the bindings of its variables.
  * Optionally every step is recorded (rule, redex, contractum) so the
    certificate checker in `Obj3/Cert` can re-validate it.
-/
import Obj3.Core.Match

namespace Obj3

/-- One recorded rewrite step: `redex` was replaced by `contractum`
    using rule number `rule` of the module (or a built-in), with matching
    substitution `subst`.  `rest` holds the arguments of an associative
    operator that were left untouched by an A/AC extension: `before` and
    `after` for A, `before` only for AC. -/
structure Step where
  rule : Nat
  subst : Subst
  redex : Term
  contractum : Term
  before : Array Term := #[]
  after : Array Term := #[]
  builtin : Bool := false
  /-- Indices into `RState.conds` of the condition evaluations that
      justified this step, one per condition of the rule. -/
  conds : Array Nat := #[]
  /-- Argument positions from the root of the term being normalized
      down to the rewritten node, and the term that replaced the node
      (the contractum, or for an extension the whole new node). -/
  path : List Nat := []
  node : Term := default
  deriving Inhabited

/-- A recorded evaluation of a rule condition `start` to `result`
    (a true value), with its own steps. -/
structure CondRec where
  start : Term
  steps : Array Step
  result : Term
  deriving Inhabited

structure RState where
  rewrites : Nat := 0
  limit : Nat := 5000000
  record : Bool := false
  /-- stop recording (but keep rewriting) after this many steps -/
  recordMax : Nat := 20000
  overflow : Bool := false
  steps : Array Step := #[]
  conds : Array CondRec := #[]
  pendingConds : Array Nat := #[]
  /-- Current position, innermost first (only kept while recording). -/
  path : List Nat := []
  trace : Bool := false
  log : Array String := #[]
  deriving Inhabited

abbrev RM := ExceptT String (StateM RState)

/-- Native built-in rules (`bq`), keyed by name.  The function receives
    the bindings of the left side's variables, in order of occurrence. -/
abbrev BuiltinFn := Ctx → Array Term → Option Term

def isTrue (c : Ctx) (t : Term) : Bool :=
  match t with
  | .app o #[] _ _ => (c.op o).name == ["true"] && (c.op o).module == "TRUTH-VALUE"
  | _ => false

section
variable (c : Ctx) (builtins : String → Option BuiltinFn)

def defaultStrat (n : Nat) : List Int := (List.range n).map (fun i => Int.ofNat (i+1)) ++ [0]

def rulesFor (o : OpId) : Array Nat :=
  let info := c.op o
  match c.mod.ruleIdx.get? info.nameKey with
  | some rs => rs.filter (fun i =>
      match c.mod.rules[i]!.lhs with
      | .app o' _ _ _ => c.sameOp o o'
      | _ => false)
  | none => #[]

def violatesIdCond (r : Rule) (σ : Subst) : Bool :=
  r.idCond.any fun bad => bad.all fun (x, v) =>
    match σ.lookup x with
    | some t => eqAC c t v
    | none => false

mutual

partial def normalize (t : Term) : RM Term := do
  match t with
  | .var .. | .lit .. => return t
  | .app o args _ nf =>
    if nf then return t
    let info := c.op o
    let strat := info.strat.getD (defaultStrat args.size)
    reduce t strat

/-- Normalize argument `k` of the current node, keeping the position. -/
partial def normalizeAt (k : Nat) (a : Term) : RM Term := do
  if !(← get).record then return ← normalize a
  modify fun s => { s with path := k :: s.path }
  let r ← normalize a
  modify fun s => { s with path := s.path.tail }
  return r

partial def reduce (t : Term) (strat : List Int) : RM Term := do
  match t with
  | .app o args _ _ =>
    match strat with
    | [] => return t.markNF
    | i :: rest =>
      if i == 0 then
        match ← applyRules t with
        | some t' => normalize t'
        | none => reduce t rest
      else if i < 0 then reduce t rest
      else
        let info := c.op o
        if info.assoc then
          -- reduce all arguments, then the top only (as rew$!reduce does)
          let mut args' := #[]
          let mut changed := false
          let mut j := 0
          for a in args do
            let a' ← normalizeAt j a
            j := j + 1
            if !a'.isNF || !(a' == a) then changed := true
            args' := args'.push a'
          let t' := if changed then mkApp c o args' else
            match t with
            | .app o _ s nf => .app o args' s nf
            | _ => t
          match t' with
          | .app o' _ _ _ =>
            if c.sameOp o o' then reduce t' [0] else normalize t'
          | _ => normalize t'
        else
          let k := i.toNat - 1
          if k < args.size then
            let a := args[k]!
            let a' ← normalizeAt k a
            let t' := if a' == a then
                match t with
                | .app o as s nf => .app o (as.set! k a') s nf
                | _ => t
              else mkApp c o (args.set! k a')
            match t' with
            | .app o' _ _ _ => if o' == o || c.sameOp o o' then reduce t' rest else normalize t'
            | _ => normalize t'
          else reduce t rest
  | _ => return t

/-- Try the module's rules at the top of `t`; the first rule that applies
    gives the result. -/
partial def applyRules (t : Term) : RM (Option Term) := do
  match t with
  | .app o _ _ _ =>
    let info := c.op o
    -- retracts r:A>B(t) disappear once t has sort B
    if let some (_, to) := info.retract then
      let a := t.args[0]!
      if c.le a.sort to then
        countStep 0 [] t a true a
        return some a
      else return none
    let rs := rulesFor c o
    for ri in rs do
      if let some t' ← applyRule ri t then return some t'
    return none
  | _ => return none

partial def countStep (ri : Nat) (σ : Subst) (redex contractum : Term) (bi : Bool)
    (node : Term) (before after : Array Term := #[]) : RM Unit := do
  let s ← get
  if s.rewrites ≥ s.limit then throw "rewrite limit exceeded"
  let s := if s.record && s.steps.size ≥ s.recordMax then { s with record := false, overflow := true } else s
  set { s with rewrites := s.rewrites + 1,
               steps := if s.record then
                 s.steps.push { rule := ri, subst := σ, redex, contractum,
                                before, after, builtin := bi, conds := s.pendingConds,
                                path := s.path.reverse, node }
                 else s.steps,
               pendingConds := #[] }

/-- Instantiate the right side, or run the built-in. -/
partial def instRhs (r : Rule) (σ : Subst) : Option Term :=
  match r.rhs with
  | .term rhs => some (Subst.apply c σ rhs)
  | .builtin nm =>
    match builtins nm with
    | some f =>
      let vs := r.lhs.vars.map (fun (x, _) => (σ.lookup x).getD (.var x 0))
      f c vs
    | none => none

/-- Check the condition of `r` under `σ` and build the contractum. -/
partial def fire (r : Rule) (σ : Subst) : RM (Option Term) := do
  if violatesIdCond c r σ then return none
  modify fun s => { s with pendingConds := #[] }
  match r.cond with
  | none => return instRhs r σ
  | some cnd =>
    let start := Subst.apply c σ cnd
    let mark := (← get).steps.size
    let savedPath := (← get).path
    modify fun s => { s with path := [] }
    let cv ← normalize start
    modify fun s => { s with path := savedPath }
    let ok := isTrue c cv
    let res := if ok then instRhs r σ else none
    let s ← get
    if s.record then
      -- move the condition's steps out of the main list
      let sub := s.steps.extract mark s.steps.size
      let s := { s with steps := s.steps.extract 0 mark, pendingConds := #[] }
      if res.isSome then
        set { s with conds := s.conds.push { start, steps := sub, result := cv },
                     pendingConds := #[s.conds.size] }
      else set s
    return res

partial def applyRule (ri : Nat) (t : Term) : RM (Option Term) := do
  let r := c.mod.rules[ri]!
  -- the rule itself
  let res ← matchK c r.lhs t [] (fun σ => do
    match ← fire r σ with
    | some t' => return some (σ, t')
    | none => return none)
  match res with
  | some (σ, t') =>
    countStep ri σ t t' (r.rhs matches .builtin _) t'
    return some t'
  | none =>
  -- extensions for associative operators
  match t, r.lhs with
  | .app f ss _ _, .app _ ps _ _ =>
    let info := c.op f
    if !info.assoc || r.kind == "retract" then return none
    if info.comm then
      let res ← matchAC c f ps.toList ss [] (some ()) (fun σ => do
        match σ.lookup "%rest" with
        | none => return none
        | some restT =>
          let σ' := σ.filter (·.1 != "%rest")
          match ← fire r σ' with
          | some t' => return some (σ', t', restT)
          | none => return none)
      match res with
      | some (σ, t', restT) =>
        let redex := mkGroup c f (ss.filter (fun _ => true))
        let restArgs := assocArgs c f restT
        let lhsInst := match msetRemove c ss restArgs with
          | some xs => mkGroup c f xs
          | none => redex
        let result := mkApp c f #[t', restT]
        countStep ri σ lhsInst t' (r.rhs matches .builtin _) result restArgs
        return some result
      | none => return none
    else
      -- A extensions: match a proper contiguous window of the arguments
      let n := ss.size
      let m := ps.size
      for len in [m:n] do
        for i in [0:n - len + 1] do
          let window := (ss.extract i (i+len)).toList
          let res ← matchSeq c f ps.toList window [] (fun σ => do
            match ← fire r σ with
            | some t' => return some (σ, t')
            | none => return none)
          if let some (σ, t') := res then
            let before := ss.extract 0 i
            let after := ss.extract (i+len) n
            let result := mkApp c f (before.push t' ++ after)
            countStep ri σ (mkGroup c f window.toArray) t' (r.rhs matches .builtin _) result before after
            return some result
      return none
  | _, _ => return none

end
end

/-- Reduce a term in a module context, returning the normal form and the
    number of rewrites. -/
def reduceTerm (c : Ctx) (builtins : String → Option BuiltinFn) (t : Term)
    (record := false) : Except String Term × RState :=
  let (r, s) := (normalize c builtins t).run.run { record }
  (r, s)

end Obj3
