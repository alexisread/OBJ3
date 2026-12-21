/-
  Module bodies, module expressions (including instantiation of
  parameterized modules), views, and the command loop.

  Parameterized modules are kept as templates (their token range) and
  re-elaborated for each instance, with the parameter's sorts and
  operators bound by the view.  This replaces the Lisp code's
  copy-and-rename machinery in `modexp/` for the cases the examples use.
-/
import Obj3.Front.Top
import Obj3.Cert.Export

namespace Obj3

structure Scope where
  /-- sort name aliases (parameter sorts bound by a view) -/
  sortAlias : List (String × SortId) := []
  /-- module parameters in scope: name to the module expression it stands for -/
  paramSubst : List (String × Array String) := []
  /-- the module under construction (for sorts used as actual parameters) -/
  curMod : Option Module := none
  deriving Inhabited

/-- Extra elaboration state not stored in `TopState` (kept separate to
    stay close to the Lisp structure). -/
initialize scopeRef : IO.Ref Scope ← IO.mkRef {}

def findSort (m : Module) (name : String) : TopM (Option SortId) := do
  let sc ← scopeRef.get
  match sc.sortAlias.find? (·.1 == name) with
  | some (_, s) => return some s
  | none => return findSortIn (← get).env m name

def findSort! (m : Module) (name : String) : TopM SortId := do
  match ← findSort m name with
  | some s => return s
  | none =>
    throw (IO.userError s!"sort not defined: {name}")

def tokenizeStr (s : String) : Array String := (tokenize s).map (·.text)

/-- Import BOOL unless the module already has the sort Bool
    (`mod_eval$$include_BOOL`). -/
def ensureBool (m : Module) : TopM Module := do
  let s ← get
  if !s.includeBool then return m
  if m.sorts.any (fun x => s.env.sorts[x]!.name == "Bool" && s.env.sorts[x]!.module == "TRUTH-VALUE") then
    return m
  match s.env.modules.get? "BOOL" with
  | some b => return (← importInto m b "protecting").refresh (← get).env
  | none => return m

def lookupSort (sm : List (String × SortId)) (n : String) : Option SortId :=
  match sm.find? (fun p => p.1 == n) with
  | some p => some p.2
  | none => none

/-- Sorts a view has to map: those of the theory and of the theories it
    is built from, but not those of protected objects such as BOOL. -/
def theorySorts (th : Module) : TopM (Array SortId) := do
  let env := (← get).env
  return th.sorts.filter fun s =>
    let mn := env.sorts[s]!.module
    mn == th.name || (match env.modules.get? mn with
      | some m => m.kind == "th"
      | none => false)

def theoryOps (th : Module) : TopM (Array OpId) := do
  let env := (← get).env
  return th.ops.filter fun o =>
    let mn := env.ops[o]!.module
    env.ops[o]!.retract.isNone && (mn == th.name || (match env.modules.get? mn with
      | some m => m.kind == "th"
      | none => false))

/-- Default images for theory operators that a view does not mention: the
    operator of the same name if there is one, else one with the right rank. -/
def defaultOps (th target : Module) (sm : List (String × SortId))
    (om : List (String × (Array String × Term))) :
    TopM (List (String × (Array String × Term))) := do
  let env := (← get).env
  let mut om := om
  let mapS (s : SortId) : SortId := (lookupSort sm env.sorts[s]!.name).getD s
  for o in ← theoryOps th do
    let info := env.ops[o]!
    if om.any (·.1 == info.nameKey) then continue
    match target.ops.find? (fun o2 => env.ops[o2]!.nameKey == info.nameKey && env.ops[o2]!.aliasOf.isSome) with
    | some o2 => om := (info.nameKey, env.ops[o2]!.aliasOf.get!) :: om
    | none =>
      if target.ops.any (fun o2 => env.ops[o2]!.nameKey == info.nameKey && env.ops[o2]!.arity.size == info.arity.size) then continue
      let ar := info.arity.map mapS
      let co := mapS info.coarity
      let cands := target.ops.filter fun o2 =>
        let i2 := env.ops[o2]!
        i2.aliasOf.isNone && i2.retract.isNone && i2.arity == ar && i2.coarity == co
      let cands := let own := cands.filter (fun o2 => env.ops[o2]!.module == target.name)
        if own.isEmpty then cands else own
      match cands[0]? with
      | some o2 =>
        let vs := (List.range ar.size).toArray.map (fun i => s!"%v{i}")
        let args := (List.range ar.size).toArray.map (fun i => Term.var s!"%v{i}" ar[i]!)
        om := (info.nameKey, (vs, .app o2 args co false)) :: om
      | none => pure ()
  return om

/-! ## Module expressions -/

/-- Split a token list at top-level occurrences of `sep`. -/
def splitTop (toks : Array String) (sep : String) : Array (Array String) := Id.run do
  let mut res := #[]
  let mut cur := #[]
  let mut depth : Int := 0
  let mut vdepth : Int := 0
  for t in toks do
    if t == "(" || t == "[" then depth := depth + 1
    if t == ")" || t == "]" then depth := depth - 1
    if t == "view" then vdepth := vdepth + 1
    if t == "endv" then vdepth := vdepth - 1
    if t == sep && depth == 0 && vdepth == 0 then
      res := res.push cur
      cur := #[]
    else cur := cur.push t
  return res.push cur

/-- Position of a top-level `*` followed by `(` ending the expression. -/
def findRenameStar (toks : Array String) : Option Nat := Id.run do
  if toks.size < 3 || toks.back! != ")" then return none
  let mut depth : Int := 0
  let mut res := none
  for i in [0:toks.size] do
    let t := toks[i]!
    if t == "(" || t == "[" then depth := depth + 1
    if t == ")" || t == "]" then depth := depth - 1
    if t == "*" && depth == 0 && toks[i+1]? == some "(" then res := some i
  -- the parenthesized group after * must close at the end
  match res with
  | some i =>
    let mut d : Int := 0
    for j in [i+1:toks.size] do
      let t := toks[j]!
      if t == "(" then d := d + 1
      if t == ")" then
        d := d - 1
        if d == 0 && j != toks.size - 1 then return none
    return some i
  | none => return none

/-- Rename sorts and operators of a module (`M * (...)`): renamed sorts and
    every operator whose rank mentions them get fresh copies; rules are
    translated. -/
def renameModule (base : Module) (inner : Array String) : TopM Module := do
  let name := base.name ++ " * (" ++ tokStr inner ++ ")"
  if let some m ← getModule? name then return m
  let env0 := (← get).env
  let mut sortMap : Std.HashMap SortId SortId := {}
  let mut opRen : List (List String × List String) := []
  for item in splitTop inner "," do
    if item.isEmpty then continue
    match item.findIdx? (· == "to") with
    | some ti =>
      let lhs := item.extract 1 ti
      let rhs := item.extract (ti+1) item.size
      if item[0]! == "sort" then
        match findSortIn env0 base (tokStr lhs) with
        | some sid =>
          let s ← get
          let nid := s.env.sorts.size
          set { s with env := { s.env with sorts := s.env.sorts.push { name := tokStr rhs, module := name } } }
          sortMap := sortMap.insert sid nid
        | none => warn s!"Warning: renaming: sort not found {tokStr lhs}"
      else if item[0]! == "op" then
        -- drop an optional rank `: ... -> ...`
        let lhs := match lhs.findIdx? (· == ":") with
          | some ci => lhs.extract 0 ci
          | none => lhs
        opRen := (stripParens lhs, stripParens rhs) :: opRen
    | none => pure ()
  let mapS (s : SortId) : SortId := sortMap.getD s s
  let mut opMap : Std.HashMap OpId OpId := {}
  let mut newOps : Array OpId := #[]
  for o in base.ops do
    let info := (← get).env.ops[o]!
    let newName := (opRen.find? (·.1 == info.name)).map (·.2)
    let arity := info.arity.map mapS
    let coar := mapS info.coarity
    if newName.isNone && arity == info.arity && coar == info.coarity then
      newOps := newOps.push o
    else
      let nm := newName.getD info.name
      let (prec, form, isStd) :=
        if newName.isSome then computeForm nm arity info.assoc (some info.prec) none
        else (info.prec, info.form.map (fun f => match f with
                | .arg p s => .arg p (mapS s)
                | t => t), info.isStandard)
      let s ← get
      let o' := s.env.ops.size
      let ni : OpInfo := { info with name := nm, nameKey := " ".intercalate nm, arity := arity, coarity := coar }
      let ni := { ni with prec := prec, form := form, isStandard := isStd }
      set { s with env := { s.env with ops := s.env.ops.push ni } }
      opMap := opMap.insert o o'
      newOps := newOps.push o'
  let sorts := base.sorts.map mapS
  let subs := base.subs.map (fun (a, b) => (mapS a, mapS b))
  let mut m : Module := { base with name, sorts, subs, ops := newOps, rules := #[], ruleIdx := {} }
  m := { m with principal := base.principal.map mapS }
  m := { m with vars := base.vars.fold (fun acc x s => acc.insert x (mapS s)) {} }
  m := m.refresh (← get).env
  let c : Ctx := { env := (← get).env, mod := m }
  let rec tr (t : Term) : Term :=
    match t with
    | .var x s => .var x (mapS s)
    | .app o as _ _ => mkApp c (opMap.getD o o) (as.map tr)
    | t => t
  -- identities of copied operators
  for (o, o') in opMap.toList do
    let info := (← get).env.ops[o]!
    if let some id := info.idElem then
      modify fun s => { s with env := { s.env with ops := s.env.ops.modify o' (fun i => { i with idElem := some (tr id) }) } }
  let c : Ctx := { env := (← get).env, mod := m }
  let _ := c
  for r in base.rules do
    let rhs := match r.rhs with
      | .term t => Rhs.term (tr t)
      | b => b
    let idCond := r.idCond.map (fun b => b.map (fun (x, t) => (x, tr t)))
    m ← addRuleToModule m { r with lhs := tr r.lhs, rhs, cond := r.cond.map tr, idCond, uid := 0 }
  m := m.refresh (← get).env
  let mfinal := m
  modify fun s => { s with env := { s.env with modules := s.env.modules.insert name mfinal } }
  return mfinal

mutual

partial def evalModExp (toks0 : Array String) : TopM Module := do
  let sc ← scopeRef.get
  let toks0 := if sc.paramSubst.isEmpty then toks0 else
    toks0.foldl (fun acc t => match sc.paramSubst.find? (·.1 == t) with
      | some (_, r) => acc ++ r
      | none => acc.push t) #[]
  let toks := (stripParens toks0).toArray
  -- `M with N1 and N2`: M, sharing N1 and N2 (which is what we always do)
  let toks := (splitTop toks "with")[0]!
  let parts := splitTop toks "+"
  if parts.size > 1 then
    -- sum: a module importing all parts
    let name := " + ".intercalate (parts.toList.map tokStr)
    if let some m ← getModule? name then return m
    let mut m ← newModule name "obj"
    for p in parts do
      let pm ← evalModExp p
      m ← importInto m pm "protecting"
    m ← finalizeModule m
    let s ← get
    set { s with env := { s.env with modules := s.env.modules.insert name m } }
    return m
  -- renaming `M * (sort A to B, op f to g)`
  if let some starIdx := findRenameStar toks then
    let base ← evalModExp (toks.extract 0 starIdx)
    let inner := toks.extract (starIdx + 2) (toks.size - 1)
    return ← renameModule base inner
  -- `NAME is MODEXP` names a module expression
  if toks.size ≥ 3 && toks[1]! == "is" then
    let m ← evalModExp (toks.extract 2 toks.size)
    modify fun s => { s with env := { s.env with modules := s.env.modules.insert toks[0]! m } }
    return m
  -- `(M * (...))[args]`: instantiate, then rename
  if toks.size ≥ 4 && toks[0]! == "(" && toks.back! == "]" then
    let mut d : Int := 0
    let mut close := 0
    for i in [0:toks.size] do
      if toks[i]! == "(" then d := d + 1
      if toks[i]! == ")" then
        d := d - 1
        if d == 0 then
          close := i
          break
    if close > 0 && toks[close+1]? == some "[" then
      let inner := toks.extract 1 close
      let args := splitTop (toks.extract (close+2) (toks.size - 1)) ","
      match findRenameStar inner with
      | some si =>
        let base := inner.extract 0 si
        let ren := inner.extract (si + 2) (inner.size - 1)
        match base.toList with
        | [nm] =>
          let inst ← instantiate nm args
          return ← renameModule inst ren
        | _ => throw (IO.userError s!"bad module expression: {tokStr toks}")
      | none =>
        match stripParens inner with
        | [nm] => return ← instantiate nm args
        | _ => throw (IO.userError s!"bad module expression: {tokStr toks}")
  match toks.toList with
  | [name] =>
    match ← getModule? name with
    | some m => return m
    | none => throw (IO.userError s!"undefined module: {name}")
  | name :: "[" :: rest =>
    let argToks := (rest.toArray.extract 0 (rest.length - 1))
    if rest.getLast? != some "]" then throw (IO.userError s!"bad module expression {tokStr toks}")
    instantiate name (splitTop argToks ",")
  | _ => throw (IO.userError s!"bad module expression: {tokStr toks}")

/-- Instantiate a parameterized module template with actual arguments. -/
partial def instantiate (name : String) (args0 : Array (Array String)) : TopM Module := do
  let sc0 ← scopeRef.get
  let args := args0.map fun a => a.foldl (fun acc t => match sc0.paramSubst.find? (·.1 == t) with
      | some (_, r) => acc ++ r
      | none => acc.push t) #[]
  -- a sort of the module under construction may be an actual parameter
  let args ← args.mapM fun a => do
    if a.size == 1 && (← getModule? a[0]!).isNone && !(← get).views.contains a[0]! then
      match sc0.curMod with
      | some cm =>
        match findSortIn (← get).env cm a[0]! with
        | some sid => pure #["%sort:" ++ toString sid]
        | none => pure a
      | none => pure a
    else pure a
  let some tmpl := (← get).templates.get? name
    | throw (IO.userError s!"undefined parameterized module: {name}")
  if tmpl.params.size != args.size then
    throw (IO.userError s!"wrong number of parameters for {name}")
  let instName := name ++ "[" ++ ", ".intercalate (args.toList.map tokStr) ++ "]"
  if let some m ← getModule? instName then return m
  -- bind each parameter
  let mut bindings : Array (String × Module × List (String × SortId) × List (String × (Array String × Term))) := #[]
  for i in [0:args.size] do
    let (pname, thName) := tmpl.params[i]!
    let th ← evalModExp (tokenizeStr thName)
    let (actual, sortMap, opMap) ← resolveView th args[i]!
    bindings := bindings.push (pname, actual, sortMap, opMap)
  -- elaborate the body under the bindings
  let saved := (← get).input
  let savedScope ← scopeRef.get
  let s ← get
  set { s with input := { src := tmpl.src, toks := tmpl.body, pos := 0, origin := some s.range } }
  let mut m ← newModule instName tmpl.kind
  let mut aliases : List (String × SortId) := []
  let mut substs : List (String × Array String) := []
  for i in [0:bindings.size] do
    let (pname, actual, sortMap, opMap) := bindings[i]!
    let th ← evalModExp (tokenizeStr (tmpl.params.find? (·.1 == pname)).get!.2)
    for (sn, sid) in sortMap do
      aliases := (sn, sid) :: (sn ++ "." ++ pname, sid) :: aliases
    -- operator aliases for theory operators mapped by the view
    let mut aliasOps : Array OpId := #[]
    for (key, (vs, target)) in opMap do
      let env := (← get).env
      for o in th.ops do
        let info := env.ops[o]!
        if info.nameKey == key then
          let arity := info.arity.map (fun s =>
            match sortMap.find? (·.1 == env.sorts[s]!.name) with
            | some (_, s') => s'
            | none => s)
          let coar := match sortMap.find? (·.1 == env.sorts[info.coarity]!.name) with
            | some (_, s') => s'
            | none => info.coarity
          let o' := env.ops.size
          let s ← get
          let form := info.form.map (fun f => match f with
            | .arg p s => .arg p (match sortMap.find? (·.1 == env.sorts[s]!.name) with
                                  | some (_, s') => s'
                                  | none => s)
            | t => t)
          let newInfo : OpInfo := { info with arity := arity, coarity := coar, form := form }
          let newInfo := { newInfo with aliasOf := some (vs, target), assoc := false, comm := false, idElem := none }
          let newInfo := { newInfo with module := instName }
          set { s with env := { s.env with ops := s.env.ops.push newInfo } }
          aliasOps := aliasOps.push o'
    -- the parameter stands for the actual module seen through the view
    let envNow := (← get).env
    let thPrincipal := (← theorySorts th)[0]?
    let imgPrincipal : Option SortId := match thPrincipal with
      | some ps => lookupSort sortMap envNow.sorts[ps]!.name
      | none => actual.principal
    let imgName := "%" ++ tokStr args[i]!
    let img : Module := { actual with name := imgName }
    let img := { img with ops := actual.ops ++ aliasOps }
    let img := { img with principal := imgPrincipal.orElse (fun _ => actual.principal) }
    let img := { img with imports := actual.imports.push ("protecting", actual.name) }
    let img := img.refresh (← get).env
    modify fun s => { s with env := { s.env with modules := s.env.modules.insert imgName img } }
    m ← importInto m img "protecting"
    substs := (pname, #[imgName]) :: substs
  scopeRef.set { sortAlias := aliases ++ savedScope.sortAlias, paramSubst := substs }
  let result ← try
      let mb ← elabBody m
      pure (some mb)
    catch e =>
      warn s!"Error: in instance {instName}: {e}"
      pure none
  scopeRef.set savedScope
  let s ← get
  set { s with input := saved }
  match result with
  | some m1 =>
    -- view aliases are only visible while elaborating the body
    let env := (← get).env
    let m1 := { m1 with ops := m1.ops.filter (fun o => env.ops[o]!.aliasOf.isNone) }
    let m2 ← finalizeModule (← ensureBool m1)
    let s ← get
    set { s with env := { s.env with modules := s.env.modules.insert instName m2 } }
    return m2
  | none => throw (IO.userError s!"cannot instantiate {instName}")

/-- Resolve an actual parameter: a module (default view), a view name,
    or an inline `view to M is ... endv`.  Returns the actual module, the
    sort map and the operator map (theory op key to vars and target). -/
partial def resolveView (th : Module) (arg : Array String) :
    TopM (Module × List (String × SortId) × List (String × (Array String × Term))) := do
  let env := (← get).env
  let thSorts ← theorySorts th
  if arg.size ≥ 1 && arg[0]! == "view" then
    -- inline view: view to M is ... endv
    let toIdx := arg.findIdx? (· == "to")
    let isIdx := arg.findIdx? (· == "is")
    match toIdx, isIdx with
    | some ti, some ii =>
      let target ← evalModExp (arg.extract (ti+1) ii)
      let body := arg.extract (ii+1) (arg.size - 1)
      viewBody th target body
    | some ti, none =>
      let target ← evalModExp (arg.extract (ti+1) (arg.size - 1))
      defaultView th target
    | _, _ => throw (IO.userError "bad view")
  else if arg.size ≥ 4 && arg[0]! == "(" && (arg.back!.startsWith "." ) then
    -- an operator as actual parameter: (op).MOD
    let modName := arg.back!.drop 1
    let opName := (arg.extract 1 (arg.size - 2)).toList
    let target ← evalModExp #[modName]
    let some o2 := target.ops.find? (fun o => env.ops[o]!.name == opName)
      | throw (IO.userError s!"operator not found: {tokStr arg}")
    let thOps ← theoryOps th
    let some o := thOps[0]? | throw (IO.userError "theory has no operator")
    let info := env.ops[o]!
    let info2 := env.ops[o2]!
    let mut sm : List (String × SortId) := []
    for i in [0:info.arity.size] do
      sm := (env.sorts[info.arity[i]!]!.name, info2.arity[i]!) :: sm
    sm := (env.sorts[info.coarity]!.name, info2.coarity) :: sm
    let vs := (List.range info.arity.size).toArray.map (fun i => s!"%v{i}")
    let args := (List.range info.arity.size).toArray.map (fun i => Term.var s!"%v{i}" info2.arity[i]!)
    return ({ target with principal := some info2.coarity }, sm, [(info.nameKey, (vs, .app o2 args info2.coarity false))])
  else if arg.size == 1 && (← get).views.contains arg[0]! then
    let v := (← get).views.get! arg[0]!
    let target ← evalModExp (tokenizeStr v.toMod)
    let some vt := (← get).templates.get? ("%view:" ++ v.name)
      | defaultView th target
    viewBody th target (vt.body.map (·.text))
  else if arg.size == 1 && arg[0]!.startsWith "%sort:" then
    let sid := (arg[0]!.drop 6).toNat!
    let some cm := (← scopeRef.get).curMod | throw (IO.userError "sort actual outside a module")
    let target := { cm with principal := some sid, name := cm.name ++ "%" ++ toString sid }
    let sm := thSorts.toList.map (fun s => (env.sorts[s]!.name, sid))
    return (target, sm, [])
  else
    let target ← evalModExp arg
    let _ := thSorts
    defaultView th target

partial def defaultView (th : Module) (target : Module) :
    TopM (Module × List (String × SortId) × List (String × (Array String × Term))) := do
  let env := (← get).env
  let thSorts ← theorySorts th
  let mut sm : List (String × SortId) := []
  for s in thSorts do
    let n := env.sorts[s]!.name
    let byName := target.sorts.find? (fun t => env.sorts[t]!.name == n)
    let tgt := match byName with
      | some t => t
      | none => target.principal.getD (target.sorts.back?.getD 0)
    sm := (n, tgt) :: sm
  return (target, sm, ← defaultOps th target sm [])

partial def viewBody (th : Module) (target : Module) (body : Array String) :
    TopM (Module × List (String × SortId) × List (String × (Array String × Term))) := do
  let env := (← get).env
  let (_, sm0, _) ← defaultView th target
  let mut sm := sm0
  let mut om : List (String × (Array String × Term)) := []
  let mut vars : List (String × String) := []   -- var name, theory sort name
  let items := splitTop body "."
  for it in items do
    if it.isEmpty then continue
    match it[0]! with
    | "sort" =>
      -- sort A to B
      match it.findIdx? (· == "to") with
      | some ti =>
        let a := tokStr (it.extract 1 ti)
        let b := tokStr (it.extract (ti+1) it.size)
        match findSortIn env target b with
        | some sb => sm := (a, sb) :: (sm.filter (·.1 != a))
        | none => throw (IO.userError s!"view: sort not found {b}")
      | none => pure ()
    | "var" | "vars" =>
      match it.findIdx? (· == ":") with
      | some ci =>
        for v in (it.extract 1 ci) do vars := (v, tokStr (it.extract (ci+1) it.size)) :: vars
      | none => pure ()
    | "op" =>
      match it.findIdx? (· == "to") with
      | some ti =>
        let lhs := it.extract 1 ti
        let rhs := it.extract (ti+1) it.size
        -- theory side: parse in the theory with view variables
        let thVars ← vars.filterMapM (fun (v, sn) => do
          return (findSortIn env th sn).map (v, ·))
        let lps ← parseTerm th lhs none thVars
        match lps[0]? with
        | some (PT.mk (.app o args _ _) _) =>
          let key := env.ops[o]!.nameKey
          let vs := args.filterMap (fun a => match a with | .var x _ => some x | _ => none)
          -- target side: variables get the mapped sorts
          let tVars := thVars.map (fun (v, s) =>
            match sm.find? (·.1 == env.sorts[s]!.name) with
            | some (_, s') => (v, s')
            | none => (v, s))
          let rps ← parseTerm target rhs none tVars
          match rps[0]? with
          | some rp =>
            let t ← convertWithRetracts target rp.term
            om := (key, (vs, t)) :: om
          | none =>
            -- op name to op name
            let tops ← parseTerm target (rhs ++ #["(", ")"]) none []
            let _ := tops
            throw (IO.userError s!"view: cannot parse {tokStr rhs}")
        | _ =>
          -- op names: `op _<_ to _lt_`
          let lname := stripParens lhs
          let rname := stripParens rhs
          let thOp := th.ops.find? (fun o => env.ops[o]!.name == lname)
          let tgOp := target.ops.find? (fun o => env.ops[o]!.name == rname)
          match thOp, tgOp with
          | some o, some o2 =>
            let info := env.ops[o]!
            let vs := (List.range info.arity.size).toArray.map (fun i => s!"%v{i}")
            let args := (List.range info.arity.size).toArray.map (fun i =>
              Term.var s!"%v{i}" env.ops[o2]!.arity[i]!)
            om := (info.nameKey, (vs, .app o2 args env.ops[o2]!.coarity false)) :: om
          | _, _ => throw (IO.userError s!"view: operator not found {tokStr lhs}")
      | none => pure ()
    | _ => pure ()
  return (target, sm, ← defaultOps th target sm om)

/-- Elaborate module items until `endo`/`endth`/`jbo`/`ht`. -/
partial def elabBody (m : Module) : TopM Module := do
  let mut m := m
  repeat
    let some tok ← curToken? | break
    let t := tok.text
    if t == "endo" || t == "endth" || t == "jbo" || t == "ht" then
      let _ ← nextTok
      break
    let before := (← get).input.pos
    beginItem tok
    try
      m ← elabItem m tok
    catch e =>
      warn s!"Error: {e}"
      -- skip the rest of the item
      let s ← get
      if s.input.pos == before then
        set { s with input := { s.input with pos := before + 1 } }
      let _ ← readUntilDot
  return m

/-- One module item (also used at top level for an open module). -/
partial def elabItem (m0 : Module) (tok : Token) : TopM Module := do
  let t := tok.text
  let m ← if ["op","ops","let","var","vars","vars-of","subsort","subsorts","eq","cq","ceq","bq","beq","cbq"].contains t
    then ensureBool m0 else pure m0
  let env := (← get).env
  let _ ← nextTok
  scopeRef.modify fun sc => { sc with curMod := some m }
  match t with
  | "pr" | "protecting" | "ex" | "extending" | "us" | "using" | "inc" | "including" =>
    let me ← readUntilDot
    let imp ← evalModExp me
    importInto m imp t
  | "sort" | "sorts" =>
    let names ← readUntilDot
    let mut m := m
    for n in names do
      let envNow := (← get).env
      let hadOwn := m.sorts.any (fun x => envNow.sorts[x]!.module == m.name)
      m ← addSort m n
      if m.principal.isNone || !hadOwn then
        m := { m with principal := m.sorts.back? }
    return m.refresh (← get).env
  | "psort" | "principal-sort" =>
    let names ← readUntilDot
    match names[0]? with
    | some n => return { m with principal := ← findSort m n }
    | none => return m
  | "bsort" =>
    let some n ← nextTok | return m
    skipSexp
    let _ ← readUntilDot
    let mut m ← addSort m n
    let sid := m.sorts.back!
    let key := if m.name == "QID" then "QId" else n
    let s ← get
    set { s with env := { s.env with builtinSorts := s.env.builtinSorts.insert key sid } }
    m := { m with builtins := m.builtins.push key }
    if m.principal.isNone then m := { m with principal := some sid }
    return m.refresh (← get).env
  | "subsort" | "subsorts" =>
    let toks ← readUntilDot
    let groups := splitTop toks "<"
    let mut m := m
    let mut sortsG : Array (Array SortId) := #[]
    for g in groups do
      let mut ss := #[]
      for n in g do ss := ss.push (← findSort! m n)
      sortsG := sortsG.push ss
    for i in [0:sortsG.size - 1] do
      for a in sortsG[i]! do
        for b in sortsG[i+1]! do
          if !m.subs.contains (a, b) then m := { m with subs := m.subs.push (a, b) }
    return m.refresh (← get).env
  | "op" | "ops" =>
    let nameToks ← readUntil [":"]
    expectTok ":"
    let arityToks ← readUntil ["->"]
    expectTok "->"
    let some coarT ← nextTok | return m
    let attrs ← if (← peekTok) == some "[" then readAttrs else pure {}
    let _ ← readUntilDot
    let arity ← arityToks.mapM (findSort! m)
    let coar ← findSort! m coarT
    let names := if t == "op" then [stripParens nameToks] else splitOpNames nameToks
    let mut m := m
    for nm in names do
      m ← declareOp m nm arity coar attrs
    propagateAttrs m
  | "var" | "vars" =>
    let names ← readUntil [":"]
    expectTok ":"
    let st ← readUntilDot
    let s ← findSort! m (tokStr st)
    return { m with vars := names.foldl (fun acc n => acc.insert n s) m.vars }
  | "let" =>
    let some name ← nextTok | return m
    let mut sortT : Option String := none
    if (← peekTok) == some ":" then
      let _ ← nextTok
      sortT ← nextTok
    expectTok "="
    let body ← readUntilDot
    let m := m.refresh env
    let ps ← parseTerm m body
    match ps[0]? with
    | none =>
      noParse m s!"let {name}" body
      return m
    | some pt =>
      let rhs ← convertWithRetracts m pt.term
      let srt ← match sortT with
        | some st => findSort! m st
        | none => pure rhs.sort
      let mut m ← declareOp m [name] #[] srt {}
      let o := m.ops.back!
      m := m.refresh (← get).env
      addRuleToModule m { lhs := .app o #[] srt false, rhs := .term rhs, origin := m.name }
  | "eq" | "cq" | "ceq" =>
    let all ← readUntilDot
    let m := m.refresh env
    let eqIdx := (splitTop all "=")
    if eqIdx.size < 2 then
      warn s!"Error: bad equation: {tokStr all}"
      return m
    let lhsT := eqIdx[0]!
    let restT := (all.extract (lhsT.size + 1) all.size)
    let (rhsT, condT) :=
      if t == "eq" then (restT, none)
      else
        let parts := splitTop restT "if"
        if parts.size ≥ 2 then (parts[0]!, some (restT.extract (parts[0]!.size + 1) restT.size))
        else (restT, none)
    let lbl := (← get).labels
    modify fun s => { s with labels := [] }
    match ← parseEquation m lhsT rhsT condT with
    | some (lhs, rhs, cond) =>
      addRuleToModule m { lhs, rhs := .term rhs, cond, label := lbl.head?, origin := m.name }
    | none => return m
  | "bq" | "beq" | "cbq" | "cbeq" =>
    -- built-in equation: left side is OBJ, right side Lisp (replaced natively)
    let lhsT ← readUntil ["="]
    expectTok "="
    skipSexp
    let rest ← readUntilDot
    let m := m.refresh env
    let ps ← parseTerm m lhsT
    match ps[0]? with
    | some pt =>
      let lhs ← convertWithRetracts m pt.term
      let key := match lhs with
        | .app o _ _ _ => m.name ++ ":" ++ "".intercalate (env.ops[o]!.name)
        | _ => ""
      let _ := rest
      if (Builtin.lookup key).isNone then
        warn s!"Warning: no native built-in for {key}"
        return m
      addRuleToModule m { lhs, rhs := .builtin key, origin := m.name }
    | none =>
      noParse m "built-in equation" lhsT
      return m
  | "[" =>
    let lbl ← readUntil ["]"]
    expectTok "]"
    modify fun s => { s with labels := lbl.toList }
    return m
  | "---" | "***" =>
    let _ ← skipComment tok
    return m
  | "--->" | "***>" =>
    let txt ← skipComment tok
    out (t ++ txt)
    emit "note" [("text", .s txt.trim)]
    return m
  | "ev" | "eval" =>
    skipSexp
    return m
  | "parse" =>
    let _ ← readUntilDot
    return m
  | "." => return m
  | "vars-of" =>
    let me ← readUntilDot
    let srcs ← if me.isEmpty then
        m.imports.toList.filterMapM (fun (_, n) => getModule? n)
      else do pure [← evalModExp me]
    let mut vs := m.vars
    for sm in srcs do
      for (x, srt) in sm.vars.toList do vs := vs.insert x srt
    return { m with vars := vs }
  | "op-as" =>
    -- op-as f : S -> S for t if c . : treated simply as a declaration
    warn "Warning: operator assertion being treated simply as a declaration"
    let nameToks ← readUntil [":"]
    expectTok ":"
    let arityToks ← readUntil ["->"]
    expectTok "->"
    let some coarT ← nextTok | return m
    let _ ← readUntil ["[", "."]
    let attrs ← if (← peekTok) == some "[" then readAttrs else pure {}
    let _ ← readUntilDot
    let arity ← arityToks.mapM (findSort! m)
    let coar ← findSort! m coarT
    let m ← declareOp m (stripParens nameToks) arity coar attrs
    return m.refresh (← get).env
  | "dfn" | "define" =>
    -- dfn NAME is MODEXP . : protecting MODEXP * (sort principal to NAME)
    let some nm ← nextTok | return m
    expectTok "is"
    let me ← readUntilDot
    let base ← evalModExp me
    let some ps := base.principal | throw (IO.userError "dfn: module has no principal sort")
    let psName := (← get).env.sorts[ps]!.name
    let ren ← renameModule base #["sort", psName, "to", nm]
    importInto m ren "protecting"
  | "as" =>
    let _ ← readUntilDot
    warn s!"Warning: '{t}' not supported yet (ignored)"
    return m
  | _ =>
    throw (IO.userError s!"unexpected token in module: {t}")

end

/-! ## Summaries for the web front end -/

def stepLimit : Nat := 300

/-- What a module declares itself (not what it imports). -/
def moduleSummary (m : Module) (params : Array (String × String) := #[]) : TopM (List (String × J)) := do
  let env := (← get).env
  let c : Ctx := { env, mod := m, tidy := true }
  let sn (s : SortId) : String := env.sorts[s]!.name
  let own := m.sorts.filter (fun s => env.sorts[s]!.module == m.name)
  let ops := m.ops.filter (fun o => env.ops[o]!.module == m.name && env.ops[o]!.aliasOf.isNone)
  let subs := m.subs.filter (fun (a, b) => own.contains a || own.contains b)
  let opJ := ops.toList.map fun o =>
    let i := env.ops[o]!
    let attrs := (if i.assoc then ["assoc"] else []) ++ (if i.comm then ["comm"] else []) ++
      (if i.idem then ["idem"] else []) ++
      (match i.idElem with
       | some t => [(if i.idRightOnly then "idr: " else "id: ") ++ printTerm c t]
       | none => []) ++
      (if i.isStandard then [] else [s!"prec {i.prec}"])
    J.o [("n", .s ((" ".intercalate i.name).replace "_ _" "__")),
         ("r", .s ((" ".intercalate (i.arity.toList.map sn)) ++ (if i.arity.isEmpty then "" else " ") ++ "-> " ++ sn i.coarity)),
         ("a", .a (attrs.map .s))]
  let eqs := (m.rules.filter (fun r => r.origin == m.name && r.kind == "")).toList.map (fun r => J.s (printRule c r))
  let vars := m.vars.toList.map fun (x, s) => J.s s!"{x} : {sn s}"
  return [("name", .s m.name), ("mk", .s m.kind),
    ("params", .a (params.toList.map fun (a, b) => J.s s!"{a} :: {b}")),
    ("imports", .a ((m.imports.filter (fun (_, n) => n != "BOOL" && n != "TRUTH" && n != "TRUTH-VALUE" && n != "UNIVERSAL" && (n.splitOn "#").length == 1)).toList.map fun (_, n) => J.s n)),
    ("sorts", .a (own.toList.map (J.s ∘ sn))),
    ("subs", .a (subs.toList.map fun (a, b) => J.s s!"{sn a} < {sn b}")),
    ("ops", .a opJ), ("vars", .a vars), ("eqs", .a eqs)]

/-! ## Module definition -/

def readParams : TopM (Array (String × String)) := do
  -- [ X :: TH , Y Z :: TH2 ]
  expectTok "["
  let toks ← readUntil ["]"]
  expectTok "]"
  let mut res := #[]
  for part in splitTop toks "," do
    let part := if part.size > 0 && ["ex","extending","us","using","pr","protecting","inc","including"].contains part[0]! then part.extract 1 part.size else part
    match part.findIdx? (· == "::") with
    | some ci =>
      for n in part.extract 0 ci do
        res := res.push (n, tokStr (part.extract (ci+1) part.size))
    | none => pure ()
  return res

def defineModule (kind : String) : TopM Unit := do
  let item0 := (← get).input.itemStart
  let some name ← nextTok | return
  let params ← if (← peekTok) == some "[" then readParams else pure #[]
  expectTok "is"
  out "=========================================="
  out s!"{kind} {name}"
  let s ← get
  if s.env.modules.contains name then
    out s!"Warning: redefining module {name}"
    modify fun s => { s with memo := {} }
  let startPos := s.input.pos
  let mut m ← newModule name kind
  -- parameters: elaborate the theory as a module named after the parameter
  let savedScope ← scopeRef.get
  let mut substs : List (String × Array String) := []
  for (pname, thName) in params do
    let th ← evalModExp (tokenizeStr thName)
    let pm ← paramCopy th pname
    modify fun s => { s with env := { s.env with modules := s.env.modules.insert pm.name pm } }
    substs := (pname, #[pm.name]) :: substs
    m ← importInto m pm "protecting"
  scopeRef.set { savedScope with paramSubst := substs ++ savedScope.paramSubst }
  try
    m ← elabBody m
  finally
    scopeRef.set savedScope
  m ← ensureBool m
  m ← finalizeModule m
  let s ← get
  let endPos := s.input.pos
  let body := s.input.toks.extract startPos endPos
  let tmpl : Template := { name, kind, params, body, src := s.input.src }
  set { s with env := { s.env with modules := s.env.modules.insert name m },
               templates := s.templates.insert name tmpl,
               cur := some name,
               input := { s.input with itemStart := item0 } }
  emit "module" (← moduleSummary m params)
where
  /-- A copy of theory `th` whose own sorts and operators belong to the
      parameter `pname` (re-elaborated from the theory's template). -/
  paramCopy (th : Module) (pname : String) : TopM Module := do
    match (← get).templates.get? th.name with
    | none => return th
    | some tmpl =>
      let key := pname ++ "::" ++ th.name ++ "#" ++ toString (← get).nextUid
      let saved := (← get).input
      let s ← get
      set { s with input := { src := tmpl.src, toks := tmpl.body, pos := 0, origin := some s.range } }
      let mut pm ← newModule pname tmpl.kind
      pm ← elabBody pm
      pm ← finalizeModule pm
      let s ← get
      set { s with input := saved }
      return { pm with name := key }

def defineView : TopM Unit := do
  -- view NAME from TH to M is ... endv   |  view NAME of M as TH is ... endv
  let some name ← nextTok | return
  let toks ← readUntil ["is", "endv"]
  let mut fromTh := ""
  let mut toMod := ""
  match toks.findIdx? (· == "from"), toks.findIdx? (· == "to") with
  | some fi, some ti =>
    fromTh := tokStr (toks.extract (fi+1) ti)
    toMod := tokStr (toks.extract (ti+1) toks.size)
  | _, _ =>
    match toks.findIdx? (· == "of"), toks.findIdx? (· == "as") with
    | some oi, some ai =>
      toMod := tokStr (toks.extract (oi+1) ai)
      fromTh := tokStr (toks.extract (ai+1) toks.size)
    | _, _ => pure ()
  out "=========================================="
  out s!"view {name}"
  emit "info" [("text", .s s!"view {name} from {fromTh} to {toMod}")]
  let s ← get
  let startPos := s.input.pos
  if (← peekTok) == some "is" then
    let _ ← nextTok
    let _ ← readUntil ["endv", "weiv", "endview"]
  let s ← get
  let body := s.input.toks.extract (startPos + 1) s.input.pos
  let _ ← nextTok
  set { (← get) with
        views := s.views.insert name { name, fromTh, toMod, sortMap := [], opMap := [] },
        templates := s.templates.insert ("%view:" ++ name)
          { name, kind := "view", params := #[], body, src := s.input.src } }

/-! ## Reduction -/

def builtinTable : String → Option BuiltinFn := Builtin.lookup

def currentModule : TopM (Option Module) := do
  let s ← get
  if let some m := s.openMod then return some m
  match s.cur with
  | some n => getModule? n
  | none => return none

/-- Longest derivation the web front end certifies. -/
def certMax : Nat := 2000

def doReduce : TopM Unit := do
  let mut modName : Option (Array String) := none
  if (← peekTok) == some "in" then
    let _ ← nextTok
    let me ← readUntil [":"]
    expectTok ":"
    modName := some me
  let termT ← readUntilDot
  let m ← match modName with
    | some me => evalModExp me
    | none => do
      match ← currentModule with
      | some m => pure m
      | none => throw (IO.userError "no current module")
  let m := m.refresh (← get).env
  if modName.isSome && (← get).openMod.isNone then
    modify fun s => { s with cur := some m.name }
  out "=========================================="
  let ps ← parseTerm m termT
  match ps[0]? with
  | none =>
    noParse m "this term" termT
    out "No successful parse for the input: "
    out (tokStr termT)
    out s!"reduce in {m.name} : err!!({tokStr termT})"
    out "rewrites: 0"
    out s!"result Err: err!!({tokStr termT})"
  | some pt =>
    let t ← convertWithRetracts m pt.term
    let c : Ctx := { env := (← get).env, mod := m, tidy := (← get).web }
    out s!"reduce in {m.name} : {printTerm c pt.term}"
    let certify := (← get).certify
    -- the open module may have extra equations, so its values are kept apart
    let memoKey := if modName.isNone && (← get).openMod.isSome then "%" else m.name
    let web := (← get).web
    let ruleText (stp : Step) : String :=
      if stp.memo then "memo" else
      match m.rules[stp.rule]? with
      | some r => if stp.builtin && !(r.rhs matches .builtin _) then "retract" else printRule c r
      | none => ""
    let names (memo : Std.HashMap OpId Term) : List (Term × String) :=
      memo.toList.filterMap fun (o, v) => if v.size < 8 then none else some (v, " ".intercalate (c.op o).name)
    let short (nm : List (Term × String)) (t : Term) : String := printTerm c (abridge nm 6 t)
    let stepJ (nm : List (Term × String)) (stp : Step) (conds : List (String × J)) : J :=
      .o ([("eq", .s (ruleText stp)), ("b", .b stp.builtin),
           ("s", .a (stp.subst.reverse.map fun (x, u) => J.s s!"{x} = {short nm u}")),
           ("f", .s (if stp.memo then printTerm c stp.redex else short nm stp.redex)),
           ("t", .s (if stp.memo then "" else short nm stp.contractum))] ++ conds)
    let (res, st) := reduceTerm c builtinTable t ((← get).traceSteps || certify || web) ((← get).memo.getD memoKey {})
    modify fun s => { s with memo := s.memo.insert memoKey st.memo }
    if (← get).traceSteps then
     for stp in st.steps do
      let lbl := (m.rules[stp.rule]?.bind (·.label)).getD (toString stp.rule)
      out s!"  [{lbl}] {printTerm c stp.redex} ---> {printTerm c stp.contractum}"
    let nm := if web then names st.memo else []
    let traceJ : List (String × J) := if !web then [] else
      [("module", .s m.name), ("input", .s (printTerm c pt.term)), ("rewrites", .n st.rewrites),
       ("steps", .a ((st.steps.toList.take stepLimit).map fun stp =>
          stepJ nm stp (if stp.conds.isEmpty then [] else
            [("c", .a (stp.conds.toList.filterMap fun i => (st.conds[i]?).map fun cr =>
              J.s (short nm cr.start)))]))),
       ("nsteps", .n st.steps.size), ("overflow", .b st.overflow)]
    match res with
    | .ok nf =>
      if web then
        let cert : J :=
          if st.overflow then .o [("ok", .null), ("why", .s "too many steps to certify")]
          else
            let nsteps := st.steps.size + st.conds.foldl (· + ·.steps.size) 0
            if nsteps > certMax then .o [("ok", .null), ("why", .s s!"skipped, {nsteps} steps")]
            else match exportCert c t nf st with
              | .error e => .o [("ok", .null), ("why", .s e)]
              | .ok (S, E, cert) =>
                .o [("ok", .b (Cert.check S E cert)), ("steps", .n cert.steps.length),
                    ("conds", .n cert.conds.length), ("trusted", .n cert.trusted.length),
                    ("memo", .n ((st.steps ++ st.conds.flatMap (·.steps)).filter (·.memo)).size)]
        emit "reduce" (traceJ ++ [("sort", .s (c.sortName nf.sort)), ("result", .s (printTerm c nf)), ("cert", cert)])
      out s!"rewrites: {st.rewrites}"
      out s!"result {c.sortName nf.sort}: {printTerm c nf}"
      if certify then
        let nsteps := st.steps.size + st.conds.foldl (· + ·.steps.size) 0
        if nsteps > 20000 then out s!"certificate: skipped ({nsteps} steps)"
        else match exportCert c t nf st with
          | .error e => out s!"certificate: not produced ({e})"
          | .ok (S, E, cert) =>
            if Cert.check S E cert then
              out s!"certificate: checked ({cert.steps.length} steps, {cert.conds.length} conditions, {cert.trusted.length} trusted built-in equations)"
            else out "certificate: REJECTED"
      modify fun s => { s with lastTerm := some (nf, m.name) }
    | .error e =>
      warn s!"Error: {e} (after {st.rewrites} rewrites)"

/-! ## Command loop -/

def readLineRest (tok : Token) : TopM String := do
  let s ← get
  let text := (restOfLine s.input.src tok.stopPos).trim
  let mut p := s.input.pos
  while p < s.input.toks.size && s.input.toks[p]!.line == tok.line do
    p := p + 1
  set { s with input := { s.input with pos := p } }
  return text

/-- Find an included file by path relative to the including file, then by
    its path from the root, then by its base name. -/
def findVfs (vfs : Std.HashMap String String) (cur path : String) : Option (String × String) :=
  let strip (p : String) := if p.endsWith ".obj" then p.dropRight 4 else p
  let dir := ((cur.splitOn "\n").headD "").splitOn "/" |>.dropLast
  let norm (ps : List String) : String := "/".intercalate
    (ps.foldl (fun acc x => if x == ".." then acc.dropLast else if x == "." || x == "" then acc else acc ++ [x]) [])
  let path := strip path
  let base := ((path.splitOn "/").getLast?).getD path
  let try1 (k : String) := (vfs.get? k).map (k, ·)
  (try1 (norm (dir ++ path.splitOn "/"))).orElse fun _ =>
  (try1 (norm (path.splitOn "/"))).orElse fun _ =>
    (vfs.toList.filter (fun (k, _) => (k.splitOn "/").getLast? == some base)).mergeSort (fun a b => a.1 ≤ b.1) |>.head?

/-- Words that begin a top-level command; used to resume after an error. -/
def commandWords : List String :=
  ["obj", "object", "th", "theory", "view", "make", "reduce", "red", "open", "openr", "close",
   "in", "input", "---", "***", "--->", "***>", "start", "apply", "show", "set", "select", "eof", "q", "quit"]

/-- Skip to the next line that begins with a command word. -/
def skipToCommand : TopM Unit := do
  modify fun s => Id.run do
    let toks := s.input.toks
    let mut p := s.input.pos
    while p < toks.size &&
        !(commandWords.contains toks[p]!.text && (p == 0 || toks[p-1]!.line != toks[p]!.line)) do
      p := p + 1
    return { s with input := { s.input with pos := p } }

mutual
partial def runInput : TopM Bool := do
  repeat
    let some tok ← curToken? | return true
    let ok ← try
        let cont ← command tok
        if !cont then return false
        pure true
      catch e =>
        out s!"Error: {e}"
        pure false
    if !ok then
      -- like obj3-to-top: abandon the rest of this input
      return true
  return true

/-- Execute one command; returns false to quit. -/
partial def command (tok : Token) : TopM Bool := do
  let t := tok.text
  -- stored `memo` values survive commands that cannot change an equation
  if !["reduce", "red", "***", "---", "***>", "--->", "obj", "th", "view", "open", "close",
       "op", "ops", "var", "vars", "sort", "sorts"].contains t then
    modify fun s => { s with memo := {} }
  match t with
  | "obj" | "object" =>
    let _ ← nextTok
    defineModule "obj"
  | "th" | "theory" =>
    let _ ← nextTok
    defineModule "th"
  | "view" =>
    let _ ← nextTok
    defineView
  | "make" =>
    let _ ← nextTok
    let some name ← nextTok | return true
    let params ← if (← peekTok) == some "[" then readParams else pure #[]
    let _ := params
    expectTok "is"
    let me ← readUntil ["endm"]
    expectTok "endm"
    out "=========================================="
    out s!"make {name}"
    let base ← evalModExp me
    let mut m ← newModule name "obj"
    m ← importInto m base "protecting"
    m ← finalizeModule m
    let s ← get
    set { s with env := { s.env with modules := s.env.modules.insert name m }, cur := some name }
    emit "module" (← moduleSummary m)
  | "reduce" | "red" =>
    let _ ← nextTok
    doReduce
  | "open" | "openr" =>
    let _ ← nextTok
    let me ← readUntilDot
    let m ← if me.isEmpty then
        match ← currentModule with
        | some m => pure m
        | none => throw (IO.userError "no current module")
      else evalModExp me
    out "=========================================="
    out s!"open {tokStr me}"
    emit "info" [("text", .s s!"opened {m.name}")]
    modify fun s => { s with memo := s.memo.insert "%" (s.memo.getD m.name {}), openMod := some m, openName := if t == "openr" then m.name else "" }
  | "close" =>
    let _ ← nextTok
    out "=========================================="
    out "close"
    modify fun s => { s with memo := if s.openName != "" then {} else s.memo.erase "%" }
    let s ← get
    match s.openMod with
    | some m =>
      if s.openName != "" then
        let m ← finalizeModule m
        set { s with env := { s.env with modules := s.env.modules.insert s.openName m }, openMod := none }
      else set { s with openMod := none }
    | none => warn "Warning: no module open"
  | "in" | "input" =>
    let _ ← nextTok
    let f ← readLineRest tok
    runFile f
  | "q" | "quit" | "eof" =>
    return false
  | "---" | "***" =>
    let _ ← nextTok
    let _ ← skipComment tok
  | "--->" | "***>" =>
    let _ ← nextTok
    let txt ← skipComment tok
    out "=========================================="
    out (t ++ txt)
    emit "note" [("text", .s txt.trim)]
  | "ev" | "eval" | "evq" | "eval-quiet" =>
    let _ ← nextTok
    skipSexp
  | "select" =>
    let _ ← nextTok
    let me ← readUntilDot
    let m ← evalModExp me
    modify fun s => { s with cur := some m.name }
  | "show" | "sh" | "set" | "do" | "compile" | "run" | "call-that" | "test" =>
    let _ ← nextTok
    let _ ← readUntilDot
    emit "warning" [("text", .s s!"{t} is not supported yet (ignored)")]
  | "start" | "apply" =>
    let _ ← nextTok
    let _ ← readUntilDot
    out "=========================================="
    out s!"{t}: proof-score commands are not supported yet"
    emit "warning" [("text", .s s!"{t} is not supported yet")]
  | "parse" =>
    let _ ← nextTok
    let _ ← readUntilDot
  | "." => let _ ← nextTok
  | "rl" | "red-loop" | "cd" | "ls" | "pwd" =>
    let _ ← nextTok
    let _ ← readLineRest tok
  | _ =>
    -- module items while a module is open
    match (← get).openMod with
    | some m =>
      if ["op","ops","var","vars","eq","cq","ceq","let","sort","sorts","subsort","subsorts",
          "pr","protecting","ex","extending","us","using","inc","including","[","vars-of","bq","cq"].contains t then
        out "=========================================="
        let m' ← elabItem m tok
        modify fun s => { s with openMod := some (m'.refresh s.env) }
      else throw (IO.userError s!"unexpected input: {t}")
    | none => throw (IO.userError s!"unexpected input: {t}")
  return true

/-- Run one command, turning a failure into an error event and resuming at
    the next command.  Returns false at the end of the input. -/
partial def step : TopM Bool := do
  let some tok ← curToken? | return false
  beginItem tok
  let before := (← get).input.pos
  try command tok
  catch e =>
    if (← get).input.pos == before then modify fun s => { s with input := { s.input with pos := before + 1 } }
    warn s!"Error: {e}"
    skipToCommand
    return true

partial def runAll : TopM Unit := do
  if ← step then runAll

partial def runFile (path : String) : TopM Unit := do
  let s ← get
  if s.web then
    let some (nm, src) := findVfs s.vfs s.input.file path
      | throw (IO.userError s!"cannot find file: {path}")
    if (s.input.file.splitOn "\n").length > 20 then throw (IO.userError "files include each other in a loop")
    let saved := s.input
    -- `file` also carries the chain of includes, to stop loops
    set { s with input := { src, toks := tokenize src, file := nm ++ "\n" ++ s.input.file, origin := some s.range } }
    runAll
    modify fun s => { s with input := saved }
    return
  let dir := (System.FilePath.mk s.input.file).parent.getD "."
  let p0 : System.FilePath := if path.startsWith "/" then path else dir / path
  let p := if (← p0.pathExists) then p0 else p0.withExtension "obj"
  let p := if (← p.pathExists) then p else
    (System.FilePath.mk (p0.toString ++ ".obj"))
  let src ← IO.FS.readFile p
  let saved := s.input
  set { s with input := { src, toks := tokenize src, file := p.toString } }
  let _ ← runInput
  modify fun s => { s with input := saved }
end

end Obj3
