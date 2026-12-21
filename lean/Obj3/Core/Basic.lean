/-
  OBJ3 in Lean 4: core data.

  Sorts, operators, terms and (elaborated, flat) modules.  This is the
  "engine" side of the port: ordinary functional code, tested against the
  Lisp implementation.  The trusted part lives in `Obj3/Cert`.

  Design notes (see docs/modernization.md, section 2):
  * Terms are immutable.  Applications cache their lowest sort and a
    "known normal form" flag, which replaces the Lisp code's destructive
    `term$!replace` plus `reduced` marks.
  * Applications of associative operators are kept flattened (n-ary, at
    least two arguments).  This replaces the Lisp code's right-associated
    binary terms plus A/AC "extensions" of rules.
  * Sorts and operators live in global tables (`Env`); a module records
    which of them are visible and its own subsort closure.
-/
import Std.Data.HashMap
import Std.Data.HashSet

namespace Obj3

abbrev SortId := Nat
abbrev OpId := Nat

structure SortInfo where
  name : String
  module : String
  deriving Inhabited, Repr

/-- Built-in constants, replacing the Lisp `bsort`s of the prelude. -/
inductive Lit where
  | nat (n : Nat)
  | int (i : Int)
  | rat (num : Int) (den : Nat)
  | float (f : Float)
  | str (s : String)        -- identifiers (ID and QID)
  deriving Inhabited

def Lit.beq : Lit → Lit → Bool
  | .nat a, .nat b => a == b
  | .int a, .int b => a == b
  | .rat a b, .rat c d => a == c && b == d
  | .float a, .float b => a == b
  | .str a, .str b => a == b
  | _, _ => false

instance : BEq Lit := ⟨Lit.beq⟩

/-- Numeric view of a literal (for arithmetic built-ins). -/
def Lit.toRat? : Lit → Option (Int × Nat)
  | .nat n => some (n, 1)
  | .int i => some (i, 1)
  | .rat n d => some (n, d)
  | _ => none

inductive Term where
  | var (name : String) (sort : SortId)
  | app (op : OpId) (args : Array Term) (sort : SortId) (nf : Bool)
  | lit (l : Lit) (sort : SortId)
  deriving Inhabited

namespace Term

def sort : Term → SortId
  | var _ s => s
  | app _ _ s _ => s
  | lit _ s => s

def isVar : Term → Bool
  | var .. => true
  | _ => false

def args : Term → Array Term
  | app _ as _ _ => as
  | _ => #[]

def head? : Term → Option OpId
  | app o _ _ _ => some o
  | _ => none

def isNF : Term → Bool
  | app _ _ _ nf => nf
  | _ => true

def markNF : Term → Term
  | app o as s _ => app o as s true
  | t => t

unsafe def samePtrImpl (a b : Term) : Bool := ptrAddrUnsafe a == ptrAddrUnsafe b

/-- True only if the two terms are the same object in memory (a shortcut:
    `false` says nothing). -/
@[implemented_by samePtrImpl] opaque samePtr (a b : Term) : Bool

/-- Structural equality ignoring the cached normal-form flag. -/
partial def eqv (t u : Term) : Bool :=
  samePtr t u || match t, u with
  | var a s, var b s' => a == b && s == s'
  | lit a _, lit b _ => a == b
  | app o as _ _, app o' bs _ _ =>
      o == o' && as.size == bs.size &&
      (Id.run do
        for i in [0:as.size] do
          if !eqv as[i]! bs[i]! then return false
        return true)
  | _, _ => false

instance : BEq Term := ⟨eqv⟩

partial def vars (t : Term) (acc : Array (String × SortId) := #[]) : Array (String × SortId) :=
  match t with
  | var n s => if acc.any (·.1 == n) then acc else acc.push (n, s)
  | app _ as _ _ => as.foldl (fun acc a => vars a acc) acc
  | lit .. => acc

partial def hasVar : Term → Bool
  | var .. => true
  | app _ as _ _ => as.any hasVar
  | lit .. => false

partial def size : Term → Nat
  | app _ as _ _ => as.foldl (fun n a => n + size a) 1
  | _ => 1

end Term

/-- Items of an operator's mixfix form, as in `mod_eval$$compute_op_form`. -/
inductive FormItem where
  | tok (s : String)
  | arg (prec : Nat) (sort : SortId)
  deriving Inhabited, Repr

inductive Poly where
  | none
  | ifThenElse
  | eqeq
  | neqeq
  deriving Inhabited, BEq, Repr

structure OpInfo where
  name : List String          -- e.g. ["_", "+", "_"], ["s", "_"], ["0"], ["f"]
  nameKey : String            -- name tokens joined, used for indexing families
  arity : Array SortId
  coarity : SortId
  module : String
  prec : Nat := 0
  form : Array FormItem := #[]
  isStandard : Bool := false  -- prefix syntax f(x, y)
  assoc : Bool := false
  comm : Bool := false
  idem : Bool := false
  idElem : Option Term := none
  idTokens : List String := [] -- identity as written (parsed after the module's ops)
  idLeftOnly : Bool := false
  idRightOnly : Bool := false
  strat : Option (List Int) := none
  memo : Bool := false
  poly : Poly := .none
  retract : Option (SortId × SortId) := none
  ctor : Bool := false
  /-- in a module instance, a theory operator mapped by a view to a term
      over the actual module: parameter variables and the target term -/
  aliasOf : Option (Array String × Term) := none
  deriving Inhabited

/-- How the right side of a rule is computed. -/
inductive Rhs where
  | term (t : Term)
  | builtin (name : String)
  deriving Inhabited

structure Rule where
  lhs : Term
  rhs : Rhs
  cond : Option Term := none
  label : Option String := none
  /-- Identity substitutions this rule must not be applied with
      (`rule$id_condition`): bindings of variables to identities. -/
  idCond : List (List (String × Term)) := []
  kind : String := ""          -- "", "ident", "idem", "retract"
  origin : String := ""        -- module that declared the rule
  uid : Nat := 0
  deriving Inhabited

structure Module where
  name : String
  kind : String := "obj"       -- obj or th
  sorts : Array SortId := #[]
  subs : Array (SortId × SortId) := #[]
  le : Std.HashSet (SortId × SortId) := {}
  comp : Std.HashMap SortId Nat := {}
  ops : Array OpId := #[]
  vars : Std.HashMap String SortId := {}
  rules : Array Rule := #[]
  /-- rules indexed by the `nameKey` of the head operator of their left side -/
  ruleIdx : Std.HashMap String (Array Nat) := {}
  /-- ops visible in this module, grouped by `nameKey` -/
  opsByName : Std.HashMap String (Array OpId) := {}
  imports : Array (String × String) := #[]   -- (mode, module name)
  params : Array (String × String) := #[]    -- (param name, theory name)
  lets : Std.HashMap String Term := {}
  /-- parse dictionary: first token (antefix) or second token (latefix)
      to the most general operators with that token -/
  parseDict : Std.HashMap String (Array OpId) := {}
  juxt : Array OpId := #[]
  /-- built-in sorts available for constants (by name) -/
  builtins : Array String := #[]
  principal : Option SortId := none
  deriving Inhabited

structure Env where
  sorts : Array SortInfo := #[]
  ops : Array OpInfo := #[]
  modules : Std.HashMap String Module := {}
  universal : SortId := 0
  /-- built-in sorts by name -/
  builtinSorts : Std.HashMap String SortId := {}
  deriving Inhabited

/-- Everything the engine needs to look at while reducing in a module. -/
structure Ctx where
  env : Env
  mod : Module
  /-- print retracts instead of hiding them -/
  showRetracts : Bool := false
  /-- leave out parentheses that `gather` makes redundant, so that
      `(a b) c` prints as `a b c` when juxtaposition associates to the left -/
  tidy : Bool := false
  /-- overloaded versions of each operator, and the rules for it, worked out
      once before a reduction (see `Ctx.prepare`); empty means not known -/
  fam : Array (Array OpId) := #[]
  rulesOf : Array (Array Nat) := #[]
  deriving Inhabited

namespace Ctx

@[inline] def op (c : Ctx) (o : OpId) : OpInfo := c.env.ops[o]!

def sortName (c : Ctx) (s : SortId) : String := (c.env.sorts[s]!).name

/-- Subsort test, `Universal` is above everything. -/
@[inline] def le (c : Ctx) (a b : SortId) : Bool :=
  a == b || b == c.env.universal || c.mod.le.contains (a, b)

def sameComp (c : Ctx) (a b : SortId) : Bool :=
  a == b || a == c.env.universal || b == c.env.universal ||
  (match c.mod.comp.get? a, c.mod.comp.get? b with
   | some x, some y => x == y
   | _, _ => false)

/-- Two operators are "the same" (subsort-overloaded instances of one
    operator) when they have the same name, the same number of arguments
    and coarities in the same connected component. -/
def sameOp (c : Ctx) (o1 o2 : OpId) : Bool :=
  o1 == o2 ||
  (let f1 := c.fam.getD o1 #[]
   -- decided by the table only if both operators belong to the module
   if !f1.isEmpty && !(c.fam.getD o2 #[]).isEmpty then f1.contains o2 else
   let a := c.op o1; let b := c.op o2
   a.nameKey == b.nameKey && a.arity.size == b.arity.size &&
   a.retract.isNone && b.retract.isNone &&
   c.sameComp a.coarity b.coarity &&
   (List.range a.arity.size).all (fun i => c.sameComp a.arity[i]! b.arity[i]!))

/-- Least upper bound of two sorts if there is a unique minimal one. -/
def lub? (c : Ctx) (a b : SortId) : Option SortId :=
  if c.le a b then some b
  else if c.le b a then some a
  else
    let ups := c.mod.sorts.filter (fun s => c.le a s && c.le b s)
    let mins := ups.filter (fun s => ups.all (fun s' => s' == s || !c.le s' s))
    if mins.size == 1 then some mins[0]! else none

/-- Overloaded versions of `o` visible in the module (same family). -/
def overloads (c : Ctx) (o : OpId) : Array OpId :=
  let f := c.fam.getD o #[]
  if !f.isEmpty then f else
  let info := c.op o
  match c.mod.opsByName.get? info.nameKey with
  | some os => os.filter (fun o' => c.sameOp o o')
  | none => #[o]

/-- Pick the lowest overloaded operator applicable to the argument sorts
    (`operator_table$lowest_operator`). -/
def lowestOp (c : Ctx) (o : OpId) (argSorts : Array SortId) : OpId := Id.run do
  if (c.op o).aliasOf.isSome then return o
  let cands := (c.overloads o).filter fun o' =>
    let ar := (c.op o').arity
    ar.size == argSorts.size &&
      (Id.run do
        for i in [0:ar.size] do
          if !c.le argSorts[i]! ar[i]! then return false
        return true)
  if cands.isEmpty then return o
  let mut best := cands[0]!
  for o' in cands do
    let cb := (c.op best).coarity
    let co := (c.op o').coarity
    if co != cb && c.le co cb then best := o'
    else if co == cb then
      -- prefer the one with smaller arity
      let ab := (c.op best).arity
      let ao := (c.op o').arity
      if (List.range ao.size).all (fun i => c.le ao[i]! ab[i]!) then best := o'
  return best

end Ctx

/-- Sort of an application, taking care of the polymorphic built-ins. -/
def polySort (c : Ctx) (info : OpInfo) (args : Array Term) : SortId :=
  match info.poly with
  | .ifThenElse =>
      if args.size == 3 then
        (c.lub? args[1]!.sort args[2]!.sort).getD c.env.universal
      else info.coarity
  | _ => info.coarity

/-- Smart constructor: flattens associative operators and selects the
    lowest overloaded operator (this is `term$!update_lowest_parse_on_top`). -/
partial def mkApp (c : Ctx) (o : OpId) (args : Array Term) : Term :=
  let info := c.op o
  if info.assoc && args.size ≥ 2 then
    -- flatten
    let flat := args.foldl (fun acc a =>
      match a with
      | .app o' as' _ _ => if c.sameOp o o' && (c.op o').assoc then acc ++ as' else acc.push a
      | _ => acc.push a) #[]
    mkFlat c o flat
  else
    let o' := c.lowestOp o (args.map (·.sort))
    let info' := c.op o'
    .app o' args (polySort c info' args) false
where
  /-- assoc case: compute sort by folding from the right -/
  mkFlat (c : Ctx) (o : OpId) (flat : Array Term) : Term :=
    if flat.size == 1 then flat[0]! else
    if flat.size == 0 then .app o #[] (c.op o).coarity false else
    Id.run do
      let n := flat.size
      let mut s := flat[n-1]!.sort
      let mut op := o
      for i' in [0:n-1] do
        let i := n - 2 - i'
        op := c.lowestOp o #[flat[i]!.sort, s]
        s := (c.op op).coarity
      return .app op flat s false

/-- Build the term for a group of arguments of an associative operator. -/
def mkGroup (c : Ctx) (o : OpId) (grp : Array Term) : Term :=
  if grp.size == 1 then grp[0]! else mkApp c o grp

/-- Arguments of `t` under the associative operator `o` (flattened). -/
def assocArgs (c : Ctx) (o : OpId) (t : Term) : Array Term :=
  match t with
  | .app o' as _ _ => if c.sameOp o o' && as.size ≥ 2 then as else #[t]
  | _ => #[t]

abbrev Subst := List (String × Term)

def Subst.lookup (σ : Subst) (x : String) : Option Term :=
  (List.find? (fun p => p.1 == x) σ).map (·.2)

/-- Apply a substitution, rebuilding with the smart constructor so that
    sorts and flattening are recomputed (`substitution$image`). -/
partial def Subst.apply (c : Ctx) (σ : Subst) : Term → Term
  | .var x s => (σ.lookup x).getD (.var x s)
  | .app o as _ _ => mkApp c o (as.map (Subst.apply c σ))
  | t => t

end Obj3
