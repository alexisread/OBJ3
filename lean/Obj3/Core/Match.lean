/-
  Matching modulo associativity and commutativity.

  This is a fresh implementation, not a transliteration of the Lisp
  matcher (`match/*.lsp`, Kirchner's architecture with Lincoln's AC
  matcher).  It works directly on flattened terms:

  * syntactic and commutative matching by decomposition;
  * associative matching as sequence matching, where a variable takes a
    non-empty contiguous block of arguments;
  * AC matching as multiset matching: non-variable patterns first (each
    takes one subject argument), then variables already bound, then a
    distribution of the remaining arguments over the free variables.

  Identity (Z) is handled the OBJ3 way, by identity completion of rules
  (see `Obj3/Front/Module.lean`), so the matcher itself does not match
  modulo identity.  Idempotence is handled by the `x op x = x` rule.

  The matcher is written in continuation-passing style over an arbitrary
  monad, so the rewriter can try the matches one at a time (lazily) and
  stop at the first one whose condition holds.  This plays the role of
  the Lisp `first_match` / `next_match` stream.
-/
import Obj3.Core.Basic

namespace Obj3

variable {m : Type → Type} [Monad m] {α : Type}

/-- Equality modulo associativity and commutativity (both terms are
    flattened, so only the order of arguments of commutative operators
    can differ). -/
partial def eqAC (c : Ctx) (a b : Term) : Bool :=
  Term.samePtr a b || match a, b with
  | .app o as _ _, .app o' bs _ _ =>
    c.sameOp o o' && as.size == bs.size &&
    (if (c.op o).comm then
      -- multiset equality
      Id.run do
        let mut rest := bs
        for x in as do
          match rest.findIdx? (eqAC c x ·) with
          | some i => rest := (rest.extract 0 i) ++ (rest.extract (i+1) rest.size)
          | none => return false
        return true
    else (List.range as.size).all (fun i => eqAC c as[i]! bs[i]!))
  | _, _ => a == b

/-- Remove the element at index `i`. -/
def Array.eraseAt (as : Array Term) (i : Nat) : Array Term :=
  (as.extract 0 i) ++ (as.extract (i+1) as.size)

/-- Remove one occurrence of each of `xs` from `as` (multiset difference);
    `none` if some element is missing. -/
def msetRemove (c : Ctx) (as xs : Array Term) : Option (Array Term) := Id.run do
  let mut rest := as
  for x in xs do
    match rest.findIdx? (eqAC c · x) with
    | some i => rest := Array.eraseAt rest i
    | none => return none
  return some rest

mutual

/-- Match pattern `p` against subject `s`, extending `σ`, and call `k` on
    each resulting substitution until it returns `some`. -/
partial def matchK (c : Ctx) (p s : Term) (σ : Subst)
    (k : Subst → m (Option α)) : m (Option α) :=
  match p with
  | .var x srt =>
    match σ.lookup x with
    | some t => if eqAC c t s then k σ else pure none
    | none => if c.le s.sort srt then k ((x, s) :: σ) else pure none
  | .lit l _ =>
    match s with
    | .lit l' _ => if l == l' then k σ else pure none
    | _ => pure none
  | .app f ps _ _ =>
    match s with
    | .app g ss _ _ =>
      if !c.sameOp f g then pure none else
      let info := c.op f
      if info.assoc then
        if info.comm then matchAC c f ps.toList ss σ none k
        else matchSeq c f ps.toList ss.toList σ k
      else if info.comm && ps.size == 2 && ss.size == 2 then do
        match ← matchList c ps.toList ss.toList σ k with
        | some r => pure (some r)
        | none => matchList c ps.toList [ss[1]!, ss[0]!] σ k
      else if ps.size == ss.size then matchList c ps.toList ss.toList σ k
      else pure none
    | _ => pure none

partial def matchList (c : Ctx) (ps ss : List Term) (σ : Subst)
    (k : Subst → m (Option α)) : m (Option α) :=
  match ps, ss with
  | [], [] => k σ
  | p :: ps', s :: ss' => matchK c p s σ (fun σ' => matchList c ps' ss' σ' k)
  | _, _ => pure none

/-- Associative (sequence) matching of flattened argument lists. -/
partial def matchSeq (c : Ctx) (f : OpId) (ps ss : List Term) (σ : Subst)
    (k : Subst → m (Option α)) : m (Option α) :=
  match ps with
  | [] => if ss.isEmpty then k σ else pure none
  | p :: ps' =>
    if ss.length < ps.length then pure none else
    match p with
    | .var x srt =>
      match σ.lookup x with
      | some t =>
        let elems := (assocArgs c f t).toList
        if ss.length ≥ elems.length && (List.zip (ss.take elems.length) elems).all (fun (a, b) => eqAC c a b) then matchSeq c f ps' (ss.drop elems.length) σ k
        else pure none
      | none =>
        let maxLen := ss.length - ps'.length
        let rec tryLen (len : Nat) : m (Option α) := do
          if len > maxLen then return none
          let grp := (ss.take len).toArray
          let t := mkGroup c f grp
          if c.le t.sort srt then
            match ← matchSeq c f ps' (ss.drop len) ((x, t) :: σ) k with
            | some r => return some r
            | none => tryLen (len + 1)
          else tryLen (len + 1)
        tryLen 1
    | _ =>
      match ss with
      | s :: ss' => matchK c p s σ (fun σ' => matchSeq c f ps' ss' σ' k)
      | [] => pure none

/-- AC (multiset) matching.  With `rest = some r` the match may leave
    unmatched subject arguments, which are passed to the continuation via
    the special variable `%rest` (used for AC extensions). -/
partial def matchAC (c : Ctx) (f : OpId) (ps : List Term) (ss : Array Term)
    (σ : Subst) (rest : Option Unit) (k : Subst → m (Option α)) : m (Option α) :=
  -- 1. non-variable patterns
  match ps.find? (fun p => !p.isVar) with
  | some p =>
    let ps' := ps.erase p
    let rec tryIdx (i : Nat) (tried : Array Term) : m (Option α) := do
      if i ≥ ss.size then return none
      let s := ss[i]!
      if tried.contains s then tryIdx (i+1) tried else
      match ← matchK c p s σ (fun σ' => matchAC c f ps' (Array.eraseAt ss i) σ' rest k) with
      | some r => return some r
      | none => tryIdx (i+1) (tried.push s)
    tryIdx 0 #[]
  | none =>
  -- 2. bound variables
  match ps.find? (fun p => match p with | .var x _ => (σ.lookup x).isSome | _ => false) with
  | some p@(.var x _) =>
    match σ.lookup x with
    | some t =>
      match msetRemove c ss (assocArgs c f t) with
      | some ss' => matchAC c f (ps.erase p) ss' σ rest k
      | none => pure none
    | none => pure none
  | _ =>
  -- 3. free variables: distribute the remaining arguments
  let xs := ps.filterMap (fun p => match p with | .var x s => some (x, s) | _ => none)
  distribute c f xs ss σ rest k

/-- Distribute `ss` over the free variables `xs` (each gets a non-empty
    sub-multiset whose sum has a sort below the variable's sort). -/
partial def distribute (c : Ctx) (f : OpId) (xs : List (String × SortId))
    (ss : Array Term) (σ : Subst) (rest : Option Unit)
    (k : Subst → m (Option α)) : m (Option α) :=
  -- a variable bound earlier in this distribution (repeated variable)
  match xs with
  | (x, _) :: xs' =>
    match σ.lookup x with
    | some t =>
      match msetRemove c ss (assocArgs c f t) with
      | some ss' => distribute c f xs' ss' σ rest k
      | none => pure none
    | none => distribute1 c f xs ss σ rest k
  | [] => distribute1 c f xs ss σ rest k

partial def distribute1 (c : Ctx) (f : OpId) (xs : List (String × SortId))
    (ss : Array Term) (σ : Subst) (rest : Option Unit)
    (k : Subst → m (Option α)) : m (Option α) :=
  match xs with
  | [] =>
    if ss.isEmpty then k σ
    else if rest.isSome then k (("%rest", mkGroup c f ss) :: σ)
    else pure none
  | [(x, srt)] =>
    if rest.isNone then
      if ss.isEmpty then pure none else
      let t := mkGroup c f ss
      if c.le t.sort srt then k ((x, t) :: σ) else pure none
    else
      -- with a rest: x takes a non-empty subset, the rest the others
      subsets c f x srt ss [] σ rest k
  | (x, srt) :: xs' =>
    let n := ss.size
    if n < (xs.map (·.1)).eraseDups.length then pure none else
    -- x takes a non-empty subset, leaving enough for the others
    subsets c f x srt ss xs' σ rest k

/-- Enumerate non-empty sub-multisets for `x` (smallest first). -/
partial def subsets (c : Ctx) (f : OpId) (x : String) (srt : SortId)
    (ss : Array Term) (xs' : List (String × SortId)) (σ : Subst) (rest : Option Unit)
    (k : Subst → m (Option α)) : m (Option α) :=
  let n := ss.size
  let need := ((xs'.map (·.1)).eraseDups.filter (fun y => y != x && (σ.lookup y).isNone)).length
  let maxTake := if rest.isSome then n - need - 1 else n - need
  bySize c f x srt ss xs' σ rest k maxTake 1

partial def bySize (c : Ctx) (f : OpId) (x : String) (srt : SortId)
    (ss : Array Term) (xs' : List (String × SortId)) (σ : Subst) (rest : Option Unit)
    (k : Subst → m (Option α)) (maxTake size : Nat) : m (Option α) := do
  if size > maxTake || size == 0 then return none
  match ← combos c f x srt ss xs' σ rest k size 0 #[] #[] with
  | some r => return some r
  | none => bySize c f x srt ss xs' σ rest k maxTake (size + 1)

/-- Choose `size` elements of `ss` from index `start` on. -/
partial def combos (c : Ctx) (f : OpId) (x : String) (srt : SortId)
    (ss : Array Term) (xs' : List (String × SortId)) (σ : Subst) (rest : Option Unit)
    (k : Subst → m (Option α)) (size start : Nat) (chosen left : Array Term) :
    m (Option α) := do
  let n := ss.size
  if chosen.size == size then
    let others := left ++ ss.extract start n
    let t := mkGroup c f chosen
    if c.le t.sort srt then
      distribute c f xs' others ((x, t) :: σ) rest k
    else return none
  else if start ≥ n then return none
  else if n - start < size - chosen.size then return none
  else
    match ← combos c f x srt ss xs' σ rest k size (start+1) (chosen.push ss[start]!) left with
    | some r => return some r
    | none => combos c f x srt ss xs' σ rest k size (start+1) chosen (left.push ss[start]!)

end

/-- First match, as a plain function. -/
def firstMatch (c : Ctx) (p s : Term) : Option Subst :=
  Id.run (matchK c p s [] (fun σ => pure (some σ)))

end Obj3
