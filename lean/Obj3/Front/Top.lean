/-
  The OBJ3 top level: reads commands from a file, elaborates modules and
  runs reductions.  Corresponds to `top/top.lsp`, `top/module_parse.lsp`
  and `top/module_eval.lsp`.
-/
import Obj3.Front.Module
import Obj3.Front.Lexer
import Obj3.Front.J

namespace Obj3

structure Input where
  src : String
  toks : Array Token
  pos : Nat := 0
  file : String := ""
  /-- start of the command or module item being processed -/
  itemStart : Nat := 0
  /-- for text that is not the main document (an included file, the body of
      a parameterized module): the range of the command that led here -/
  origin : Option (Nat × Nat) := none
  deriving Inhabited

/-- A module parameter `X :: TH`, bound when the module is instantiated. -/
structure ParamBinding where
  name : String
  theory : String
  /-- sort renaming for the parameter's sorts (theory sort name to sort) -/
  sortMap : List (String × SortId) := []
  /-- operator renaming (theory op key to op) -/
  opMap : List (String × OpId) := []
  deriving Inhabited

/-- Source of a parameterized module, kept so it can be re-elaborated
    for each instance. -/
structure Template where
  name : String
  kind : String
  params : Array (String × String)  -- (param name, theory modexp text)
  body : Array Token
  src : String
  deriving Inhabited

structure ViewDef where
  name : String
  fromTh : String
  toMod : String
  sortMap : List (String × String)
  opMap : List (List String × List String)
  deriving Inhabited

/-- A pending `apply` of a conditional rule: the focus is on the condition
    until it reduces to true or false. -/
structure Pending where
  whole : Term
  rebuild : Term → Term
  replacement : Term
  rule : String
  deriving Inhabited

structure TopState where
  env : Env := {}
  input : Input := default
  cur : Option String := none
  openMod : Option Module := none
  openName : String := ""
  includeBool : Bool := false
  labels : List String := []
  nextUid : Nat := 1
  templates : Std.HashMap String Template := {}
  views : Std.HashMap String ViewDef := {}
  retracts : Std.HashMap (SortId × SortId) OpId := {}
  showRewrites : Bool := true
  traceSteps : Bool := false
  certify : Bool := false
  quiet : Bool := false
  /-- results of reductions, for the regression harness -/
  results : Array String := #[]
  aborted : Bool := false
  lastTerm : Option (Term × String) := none
  /-- the term under study in a proof score (`start` / `apply`) -/
  focus : Option Term := none
  pending : List Pending := []
  reduceConds : Bool := false
  showRetracts : Bool := false
  /-- web front end: collect structured events instead of printing -/
  web : Bool := false
  events : Array Event := #[]
  /-- `memo` constants already computed, by module; any command that could
      change the equations clears it -/
  memo : Std.HashMap String (Std.HashMap OpId Term) := {}
  /-- files for `in` when there is no file system -/
  vfs : Std.HashMap String String := {}
  deriving Inhabited

abbrev TopM := StateT TopState IO

def TopState.range (s : TopState) : Nat × Nat :=
  match s.input.origin with
  | some r => r
  | none =>
    let stop := if s.input.pos == 0 then s.input.itemStart else
      ((s.input.toks[s.input.pos - 1]?).map (·.stopPos.byteIdx)).getD s.input.itemStart
    (s.input.itemStart, max stop s.input.itemStart)

/-- Record an event for the web front end. -/
def emit (kind : String) (data : List (String × J)) : TopM Unit := do
  let s ← get
  if s.web && !s.quiet then
    let (a, b) := s.range
    set { s with events := s.events.push { kind, start := a, stop := b, data } }

/-- Transcript text (terminal only). -/
def out (s : String) : TopM Unit := do
  if !(← get).quiet && !(← get).web then
    IO.println s
    (← IO.getStdout).flush

/-- Text shown both in the terminal and in the web front end. -/
def say (kind : String) (s : String) : TopM Unit := do
  out s
  emit kind [("text", .s s)]

def warn (s : String) : TopM Unit := do
  if s.startsWith "Error: " then out s; emit "error" [("text", .s (s.drop 7))]
  else if s.startsWith "Warning: " then out s; emit "warning" [("text", .s (s.drop 9))]
  else say "error" s

/-- Mark the start of a command or module item, for event positions. -/
def beginItem (tok : Token) : TopM Unit :=
  modify fun s => { s with input := { s.input with itemStart := tok.startPos.byteIdx } }

/-! ## Token reading -/

def peekTok : TopM (Option String) := do
  let s ← get
  return (s.input.toks[s.input.pos]?).map (·.text)

def peekTokN (n : Nat) : TopM (Option String) := do
  let s ← get
  return (s.input.toks[s.input.pos + n]?).map (·.text)

def nextTok : TopM (Option String) := do
  let s ← get
  match s.input.toks[s.input.pos]? with
  | some t =>
    set { s with input := { s.input with pos := s.input.pos + 1 } }
    return some t.text
  | none => return none

def curToken? : TopM (Option Token) := do
  let s ← get
  return s.input.toks[s.input.pos]?

def expectTok (t : String) : TopM Unit := do
  match ← nextTok with
  | some t' => if t' != t then throw (IO.userError s!"expected '{t}' but found '{t'}'")
  | none => throw (IO.userError s!"expected '{t}' but reached end of file")

/-- Read tokens up to (not including) a top-level `.` token, balancing
    parentheses. -/
def readUntilDot : TopM (Array String) := do
  let mut res := #[]
  let mut depth : Int := 0
  repeat
    match ← peekTok with
    | none => break
    | some t =>
      if t == "." && depth == 0 then
        let _ ← nextTok
        break
      if t == "(" then depth := depth + 1
      if t == ")" then depth := depth - 1
      res := res.push t
      let _ ← nextTok
  return res

/-- Read tokens up to one of the given stop tokens at depth 0 (the stop
    token is not consumed). -/
def readUntil (stops : List String) : TopM (Array String) := do
  let mut res := #[]
  let mut depth : Int := 0
  repeat
    match ← peekTok with
    | none => break
    | some t =>
      if depth == 0 && stops.contains t then break
      if t == "(" || t == "[" then depth := depth + 1
      if t == ")" || t == "]" then depth := depth - 1
      res := res.push t
      let _ ← nextTok
  return res

/-- Skip a comment: if the next token is `(`, a parenthesized group;
    otherwise the rest of the line.  Returns the comment text. -/
def skipComment (commentTok : Token) : TopM String := do
  let s ← get
  let text := restOfLine s.input.src commentTok.stopPos
  match s.input.toks[s.input.pos]? with
  | some t =>
    if t.text == "(" && t.line == commentTok.line &&
       (s.input.src.extract commentTok.stopPos t.startPos).all (fun c => c == ' ' || c == '\t') then
      -- parenthesized comment
      let mut depth : Int := 0
      repeat
        match ← nextTok with
        | none => break
        | some "(" => depth := depth + 1
        | some ")" =>
          depth := depth - 1
          if depth == 0 then break
        | _ => pure ()
      return text
    else
      -- rest of the line
      let mut p := s.input.pos
      while p < s.input.toks.size && s.input.toks[p]!.line == commentTok.line do
        p := p + 1
      set { s with input := { s.input with pos := p } }
      return text
  | none => return text

/-- Skip a Lisp s-expression (for `ev` and `bq` right sides). -/
def skipSexp : TopM Unit := do
  match ← peekTok with
  | some "(" =>
    let mut depth : Int := 0
    repeat
      match ← nextTok with
      | none => break
      | some "(" => depth := depth + 1
      | some ")" =>
        depth := depth - 1
        if depth == 0 then break
      | _ => pure ()
  | some _ => let _ ← nextTok
  | none => pure ()

/-! ## Environment helpers -/

def getModule? (name : String) : TopM (Option Module) := do
  return (← get).env.modules.get? name

def ctxOf (m : Module) : TopM Ctx := do
  return { env := (← get).env, mod := m }

def findSortIn (env : Env) (m : Module) (name : String) : Option SortId :=
  -- qualified Elt.X
  let candidates := m.sorts.filter (fun s => env.sorts[s]!.name == name)
  if candidates.size ≥ 1 then some candidates.back! else
  match name.splitOn "." with
  | [n, q] =>
    let cs := m.sorts.filter (fun s => env.sorts[s]!.name == n && env.sorts[s]!.module == q)
    if cs.size ≥ 1 then some cs.back! else
    -- qualification by an imported module name
    let cs := m.sorts.filter (fun s => env.sorts[s]!.name == n)
    cs.back?
  | _ =>
    if name == "Universal" then some env.universal else none

def addSort (m : Module) (name : String) : TopM Module := do
  let s ← get
  -- already declared in this module?
  if m.sorts.any (fun x => s.env.sorts[x]!.name == name && s.env.sorts[x]!.module == m.name) then
    return m
  let id := s.env.sorts.size
  set { s with env := { s.env with sorts := s.env.sorts.push { name, module := m.name },
                                   universal := if name == "Universal" && m.name == "UNIVERSAL" then id else s.env.universal } }
  return { m with sorts := m.sorts.push id }

def retractOp (env : Env) (a b : SortId) : TopM OpId := do
  let s ← get
  match s.retracts.get? (a, b) with
  | some o => return o
  | none =>
    let nm := s!"r:{env.sorts[a]!.name}>{env.sorts[b]!.name}"
    let info : OpInfo := { name := [nm], nameKey := nm, arity := #[a], coarity := b,
                           module := "", retract := some (a, b),
                           form := #[.tok nm, .tok "(", .arg 127 a, .tok ")"],
                           isStandard := true }
    let o := s.env.ops.size
    set { s with env := { s.env with ops := s.env.ops.push info },
                 retracts := s.retracts.insert (a, b) o }
    return o

/-- Parse a token list as a term in module `m` with extra variables. -/
def parseTerm (m : Module) (toks : Array String) (sortC : Option SortId := none)
    (extraVars : List (String × SortId) := []) : TopM (Array PT) := do
  let env := (← get).env
  let c : Ctx := { env, mod := m }
  let vars := extraVars.foldl (fun acc (x, s) => acc.insert x s) m.vars
  let p : PCtx := { ctx := c, toks, vars }
  return parseAll p (sortC.getD env.universal)

/-- Convert a raw parse, inserting retracts (allocating retract ops). -/
partial def convertWithRetracts (m : Module) (t : Term) : TopM Term := do
  match t with
  | .app o args _ _ =>
    let args' ← args.mapM (convertWithRetracts m)
    let env := (← get).env
    let c : Ctx := { env, mod := m }
    let info := c.op o
    let mut args'' := #[]
    for i in [0:args'.size] do
      let a := args'[i]!
      match info.arity[i]? with
      | some s =>
        if c.le a.sort s then args'' := args''.push a
        else
          let r ← retractOp env a.sort s
          args'' := args''.push (.app r #[a] s false)
      | none => args'' := args''.push a
    let env := (← get).env
    match info.aliasOf with
    | some (vs, target) =>
      let σ : Subst := (List.range vs.size).map (fun i => (vs[i]!, args''[i]!))
      return Subst.apply { env, mod := m } σ target
    | none => return mkApp { env, mod := m } o args''
  | t => return t

def tokStr (toks : Array String) : String := " ".intercalate toks.toList

/-! ## Rules -/

def addRuleToModule (m : Module) (r0 : Rule) : TopM Module := do
  let r ← if r0.uid == 0 then do
      let s ← get
      set { s with nextUid := s.nextUid + 1 }
      pure { r0 with uid := s.nextUid }
    else pure r0
  if m.rules.any (·.uid == r.uid) then return m
  let env := (← get).env
  match r.lhs with
  | .app o _ _ _ =>
    let k := env.ops[o]!.nameKey
    let idx := m.rules.size
    return { m with rules := m.rules.push r,
                    ruleIdx := m.ruleIdx.insert k ((m.ruleIdx.getD k #[]).push idx) }
  | _ =>
    -- never used for rewriting, but `apply` can still use it
    return { m with rules := m.rules.push r }

/-- Tokens that no operator, variable or constant of the module knows. -/
def unknownTokens (m : Module) (toks : Array String) (extra : List (String × SortId) := []) :
    TopM (List String) := do
  let env := (← get).env
  let p : PCtx := { ctx := { env, mod := m }, toks, vars := m.vars }
  let mut known : Std.HashSet String := {}
  for o in m.ops do
    for f in env.ops[o]!.form do
      if let .tok t := f then known := known.insert t
  let bad := toks.toList.filter fun t =>
    !(known.contains t || t == "(" || t == ")" || t == "," || t == "." || t.startsWith "." ||
      m.vars.contains t || extra.any (·.1 == t) || !(p.builtinConsts t).isEmpty)
  return bad.eraseDups

def noParse (m : Module) (what : String) (toks : Array String) : TopM Unit := do
  let bad ← unknownTokens m toks
  let hint := if bad.isEmpty then "" else
    (if bad.length == 1 then "\nunknown symbol: " else "\nunknown symbols: ") ++ " ".intercalate bad
  warn s!"Error: no parse for {what}: {tokStr toks}{hint}"

/-- Parse the two sides of an equation, choosing a compatible pair
    (`parser$find_rule_pair`). -/
def parseEquation (m : Module) (lhsT rhsT : Array String) (condT : Option (Array String)) :
    TopM (Option (Term × Term × Option Term)) := do
  let env := (← get).env
  let c : Ctx := { env, mod := m }
  let lhss ← parseTerm m lhsT
  if lhss.isEmpty then
    noParse m "the left side of this equation" lhsT
    return none
  let rhss ← parseTerm m rhsT
  if rhss.isEmpty then
    noParse m "the right side of this equation" rhsT
    return none
  -- choose
  let mut choice : Option (PT × PT) := none
  for l in lhss do
    if choice.isSome then break
    for r in rhss do
      if choice.isNone && !l.ill && c.le r.term.sort l.term.sort && !r.ill then choice := some (l, r)
  if choice.isNone then
    for l in lhss do
      for r in rhss do
        if choice.isNone && !l.ill && c.sameComp r.term.sort l.term.sort then choice := some (l, r)
  if choice.isNone then
    choice := some (lhss[0]!, rhss[0]!)
  let (l, r) := choice.get!
  let lhs ← convertWithRetracts m l.term
  let mut rhs ← convertWithRetracts m r.term
  if !c.le rhs.sort lhs.sort && c.sameComp rhs.sort lhs.sort then
    let ro ← retractOp env rhs.sort lhs.sort
    rhs := .app ro #[rhs] lhs.sort false
  let cond ← match condT with
    | none => pure none
    | some ct =>
      let bool := findSortIn env m "Bool"
      let cs ← parseTerm m ct bool
      if cs.isEmpty then
        noParse m "the condition" ct
        return none
      else some <$> convertWithRetracts m cs[0]!.term
  return some (lhs, rhs, cond)

/-! ## Operator declarations -/

/-- Parse the attribute list `[ ... ]`. -/
structure Attrs where
  assoc : Bool := false
  comm : Bool := false
  idem : Bool := false
  id : Option (List String) := none
  idr : Bool := false
  prec : Option Nat := none
  gather : Option (List String) := none
  strat : Option (List Int) := none
  memo : Bool := false
  poly : Bool := false
  ctor : Bool := false
  deriving Inhabited

def parseIntTok (s : String) : Option Int :=
  if s.startsWith "-" then (s.drop 1).toNat?.map (fun n => -(n : Int)) else s.toNat?.map Int.ofNat

def readAttrs : TopM Attrs := do
  let mut a : Attrs := {}
  expectTok "["
  repeat
    match ← nextTok with
    | none => break
    | some "]" => break
    | some t =>
      if t == "assoc" || t == "associative" then a := { a with assoc := true }
      else if t == "comm" || t == "commutative" then a := { a with comm := true }
      else if t == "idem" || t == "idempotent" then a := { a with idem := true }
      else if t == "memo" then a := { a with memo := true }
      else if t == "ctor" || t == "constr" || t == "intrinsic" then pure ()
      else if t == "id:" || t == "identity:" || t == "idr:" || t == "identity-rules:" then
        let item ← match ← peekTok with
          | some "(" =>
            let _ ← nextTok
            let inner ← readUntil [")"]
            let _ ← nextTok
            pure inner.toList
          | some x => do let _ ← nextTok; pure [x]
          | none => pure []
        a := { a with id := some item, idr := (t == "idr:" || t == "identity-rules:") }
      else if t == "prec" || t == "precedence" then
        match ← nextTok with
        | some n => a := { a with prec := n.toNat? }
        | none => pure ()
      else if t == "gather" || t == "gathering" then
        expectTok "("
        let g ← readUntil [")"]
        let _ ← nextTok
        a := { a with gather := some g.toList }
      else if t == "strat" || t == "strategy" then
        expectTok "("
        let g ← readUntil [")"]
        let _ ← nextTok
        a := { a with strat := some (g.toList.filterMap parseIntTok) }
      else if t == "(" then
        let g ← readUntil [")"]
        let _ ← nextTok
        a := { a with strat := some (g.toList.filterMap parseIntTok) }
      else if t == "poly" || t == "polymorphic" then
        a := { a with poly := true }
        let _ ← nextTok   -- the Lisp resolver name
      else if (parseIntTok t).isSome then
        a := { a with prec := (parseIntTok t).map Int.toNat }
      else pure ()
  return a

/-- Split the names of an `ops` declaration: single tokens or
    parenthesized groups. -/
def splitOpNames (toks : Array String) : List (List String) := Id.run do
  let mut res : Array (List String) := #[]
  let mut i := 0
  while i < toks.size do
    if toks[i]! == "(" then
      let mut depth := 1
      let mut j := i + 1
      let mut grp := #[]
      while j < toks.size && depth > 0 do
        let t := toks[j]!
        if t == "(" then depth := depth + 1
        if t == ")" then depth := depth - 1
        if depth > 0 then grp := grp.push t
        j := j + 1
      res := res.push grp.toList
      i := j
    else
      res := res.push [toks[i]!]
      i := i + 1
  return res.toList

def stripParens (toks : Array String) : List String :=
  if toks.size ≥ 2 && toks[0]! == "(" && toks.back! == ")" then
    -- only if the parens enclose everything
    let inner := toks.extract 1 (toks.size - 1)
    let balanced := inner.foldl (fun (d, ok) t =>
      let d := if t == "(" then d + 1 else if t == ")" then d - 1 else d
      (d, ok && d ≥ (0 : Int))) ((0 : Int), true)
    if balanced.2 && balanced.1 == 0 then inner.toList else toks.toList
  else toks.toList

def declareOp (m : Module) (name : List String) (arity : Array SortId) (coarity : SortId)
    (a : Attrs) : TopM Module := do
  let s ← get
  let nameKey := " ".intercalate name
  -- same declaration already present?
  if m.ops.any (fun o =>
      let i := s.env.ops[o]!
      i.nameKey == nameKey && i.arity == arity && i.coarity == coarity) then
    return m
  let (prec, form, isStandard) := computeForm name arity a.assoc a.prec a.gather
  let poly : Poly :=
    if name == ["if", "_", "then", "_", "else", "_", "fi"] && a.poly then .ifThenElse
    else if name == ["_", "==", "_"] && a.poly then .eqeq
    else if name == ["_", "=/=", "_"] && a.poly then .neqeq
    else .none
  let info : OpInfo := {
    name, nameKey, arity, coarity, module := m.name, prec, form, isStandard,
    assoc := a.assoc, comm := a.comm, idem := a.idem,
    idTokens := a.id.getD [], idRightOnly := a.idr,
    strat := a.strat, memo := a.memo, poly }
  let o := s.env.ops.size
  set { s with env := { s.env with ops := s.env.ops.push info } }
  let mut m := { m with ops := m.ops.push o }
  -- identity
  if let some idt := a.id then
    let m' := m.refresh (← get).env
    let ps ← parseTerm m' idt.toArray
    let cc : Ctx := { env := (← get).env, mod := m' }
    let ps := ps.filter (fun pt => arity.any (fun s => cc.le pt.term.sort s))
    match ps[0]? with
    | some pt =>
      let t ← convertWithRetracts m' pt.term
      let s ← get
      set { s with env := { s.env with ops := s.env.ops.modify o (fun i => { i with idElem := some t }) } }
    | none => warn s!"Error: no parse for identity for operator {nameKey}"
  return m

/-! ## Identity and idempotence rules, identity completion -/

def addTheoryRules (m : Module) (o : OpId) : TopM Module := do
  let env := (← get).env
  let info := env.ops[o]!
  let c : Ctx := { env, mod := m }
  let mut m := m
  -- finalizing a module twice (an open module) must not repeat rules
  if m.rules.any (fun r => (r.kind == "ident" || r.kind == "idem") && r.lhs.head? == some o) then return m
  if info.idem && info.arity.size == 2 then
    let v := Term.var "U_idem" info.arity[0]!
    m ← addRuleToModule m { lhs := .app o #[v, v] info.coarity false, rhs := .term v, kind := "idem", origin := m.name }
  if let some id := info.idElem then
    if info.arity.size == 2 then
      let s1 := info.arity[0]!
      let s2 := info.arity[1]!
      let mut flag := false
      if c.le id.sort s1 then
        flag := true
        let v := Term.var "X_id" s2
        m ← addRuleToModule m { lhs := .app o #[id, v] info.coarity false, rhs := .term v, kind := "ident", origin := m.name }
      if !(flag && info.comm) && c.le id.sort s2 then
        let v := Term.var "Y_id" s1
        m ← addRuleToModule m { lhs := .app o #[v, id] info.coarity false, rhs := .term v, kind := "ident", origin := m.name }
  return m

/-- Simplify identities away: `op(id, t) = t` (`term$normalize_for_identity`). -/
partial def dropIdentities (c : Ctx) : Term → Term
  | .app o args _ _ =>
    let args := args.map (dropIdentities c)
    let info := c.op o
    match info.idElem with
    | some id =>
      if info.arity.size == 2 then
        let keep := args.filter (fun a => !(a == id))
        if keep.size == args.size then mkApp c o args
        else if keep.isEmpty then id
        else if keep.size == 1 then keep[0]!
        else mkApp c o keep
      else mkApp c o args
    | none => mkApp c o args
  | t => t

/-- Does `p` match some subterm of `t`? -/
partial def occursAsSubterm (c : Ctx) (p t : Term) : Bool :=
  match t with
  | .app _ args _ _ =>
    (firstMatch c p t).isSome || args.any (occursAsSubterm c p)
  | _ => false

/-- Candidate variables for identity completion: variables that are
    arguments of an operator with an `id:` identity whose sort admits it. -/
partial def idCandidates (c : Ctx) (t : Term) (acc : Array (String × Term)) : Array (String × Term) :=
  match t with
  | .app o args _ _ =>
    let info := c.op o
    let acc := match info.idElem with
      | some id =>
        if !info.idRightOnly && info.arity.size == 2 then
          args.foldl (fun acc a => match a with
            | .var x s => if c.le id.sort s && !acc.any (·.1 == x) then acc.push (x, id) else acc
            | _ => acc) acc
        else acc
      | none => acc
    args.foldl (fun acc a => idCandidates c a acc) acc
  | _ => acc

/-- Identity completion of a rule (`mod_eval$$add_identity_completions`,
    simplified): instantiate subsets of identity-candidate variables with
    the identity, keep the useful instances and forbid the bad ones. -/
def idCompletions (c : Ctx) (r : Rule) : Array Rule × Rule := Id.run do
  if r.kind != "" then return (#[], r)
  let cands := idCandidates c r.lhs #[]
  if cands.isEmpty || cands.size > 4 then return (#[], r)
  let mut good : Array Rule := #[]
  let mut bad : List (List (String × Term)) := []
  -- all non-empty subsets
  for mask in [1:(1 <<< cands.size)] do
    let sub := (List.range cands.size).filterMap fun i =>
      if (mask >>> i) % 2 == 1 then some cands[i]! else none
    let σ : Subst := sub
    let lhs := dropIdentities c (Subst.apply c σ r.lhs)
    let rhs? := match r.rhs with
      | .term t => some (dropIdentities c (Subst.apply c σ t))
      | .builtin _ => none
    let cond := r.cond.map (fun t => dropIdentities c (Subst.apply c σ t))
    let isBad :=
      lhs.isVar ||
      (match rhs? with
       | some rhs => (r.cond.isNone && occursAsSubterm c lhs rhs) || lhs == rhs
       | none => false) ||
      (match cond with
       | some cd => occursAsSubterm c lhs cd
       | none => false)
    if isBad then bad := sub :: bad
    else
      let rhs' := match rhs? with
        | some t => Rhs.term t
        | none => r.rhs
      -- subsumed by the original rule?
      if (firstMatch c r.lhs lhs).isSome then continue
      if good.any (fun g => (firstMatch c g.lhs lhs).isSome) then continue
      good := good.push { r with lhs, rhs := rhs', cond, label := r.label.map (· ++ "-compl"), uid := 0, kind := "compl" }
  return (good, { r with idCond := bad })

/-! ## Module construction -/

def newModule (name kind : String) : TopM Module := do
  let s ← get
  set { s with nextUid := s.nextUid + 1 }
  return { name, kind }

/-- Import module `imp` into `m` (contents are shared; rules copied). -/
def importInto (m : Module) (imp : Module) (mode : String) : TopM Module := do
  let impKey := imp.name
  if m.imports.any (·.2 == impKey) then return m
  let mut m := m
  for s in imp.sorts do
    if !m.sorts.contains s then m := { m with sorts := m.sorts.push s }
  for p in imp.subs do
    if !m.subs.contains p then m := { m with subs := m.subs.push p }
  for o in imp.ops do
    if !m.ops.contains o then m := { m with ops := m.ops.push o }
  for r in imp.rules do
    m ← addRuleToModule m r
  for b in imp.builtins do
    if !m.builtins.contains b then m := { m with builtins := m.builtins.push b }
  if m.principal.isNone && imp.name != "BOOL" && (mode == "protecting" || mode == "pr" || mode == "extending" || mode == "ex" || mode == "including" || mode == "inc") then
    m := { m with principal := imp.principal }
  m := { m with imports := m.imports.push (mode, impKey) ++ (imp.imports.filter (fun i => !m.imports.any (·.2 == i.2))) }
  return m

/-- Overloaded operators below an operator with equational attributes
    inherit them (`mod_eval$$propagate_attributes`). -/
def propagateAttrs (m : Module) : TopM Module := do
  let env := (← get).env
  let m := m.refresh env
  let c : Ctx := { env, mod := m }
  let mut ops := env.ops
  for o in m.ops do
    let info := env.ops[o]!
    if info.aliasOf.isSome || info.retract.isSome || info.arity.size != 2 then continue
    for o2 in c.overloads o do
      if o2 == o then continue
      let i2 := env.ops[o2]!
      let below := c.le info.coarity i2.coarity &&
        (List.range info.arity.size).all (fun i => c.le info.arity[i]! i2.arity[i]!)
      if below && (i2.assoc || i2.comm || i2.idem || i2.idElem.isSome) then
        let cur := ops[o]!
        let upd := { cur with assoc := cur.assoc || i2.assoc, comm := cur.comm || i2.comm,
                              idem := cur.idem || i2.idem }
        let upd := if upd.idElem.isNone then { upd with idElem := i2.idElem, idRightOnly := i2.idRightOnly } else upd
        ops := ops.set! o upd
  modify fun s => { s with env := { s.env with ops := ops } }
  return m.refresh (← get).env

def finalizeModule (m : Module) : TopM Module := do
  let m ← propagateAttrs m
  let env := (← get).env
  let mut m := m.refresh env
  -- theory rules for operators declared here
  for o in m.ops do
    if env.ops[o]!.module == m.name then
      m ← addTheoryRules m o
  -- identity completion
  let c : Ctx := { env := (← get).env, mod := m }
  let rules := m.rules
  let mut m2 := { m with rules := #[], ruleIdx := {} }
  for r in rules do
    if r.origin != m.name then
      m2 ← addRuleToModule m2 r
      continue
    let (extra, r') := idCompletions c r
    m2 ← addRuleToModule m2 r'
    for e in extra do
      if !rules.any (fun q => q.lhs == e.lhs && q.kind == e.kind) then
        m2 ← addRuleToModule m2 e
  return m2.refresh (← get).env

end Obj3
