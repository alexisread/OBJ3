/-
  Term printing, following `term$print2` in `basic/term_print.lsp`:
  mixfix with parentheses where the context precedence is not above the
  operator's precedence, spaces between tokens as the Lisp code decides
  them.  Line wrapping is not reproduced (the regression comparison
  ignores white space).
-/
import Obj3.Core.Basic

namespace Obj3

/-- Characters with reader syntax (`reader$get_syntax` non-nil). -/
def isSyntaxChar (c : Char) : Bool := isSingleChar' c || c == ' ' || c == '\t' || c == '\n' || c == '\r'
where isSingleChar' (c : Char) : Bool :=
  c == '(' || c == ')' || c == ',' || c == '[' || c == ']' || c == '{' || c == '}' || c == '_'

def needSpaceToRight (tok : String) : Bool := tok.isEmpty || !isSyntaxChar tok.back
def needSpaceToLeft (tok : String) : Bool := tok.isEmpty || !isSyntaxChar tok.front
def needSpace (t1 t2 : String) : Bool := needSpaceToRight t1 && needSpaceToLeft t2
def needSpaceBars (t1 t2 : String) : Bool :=
  (t1 == "_" && (t2 == "_" || needSpaceToLeft t2)) ||
  (t2 == "_" && needSpaceToRight t1) ||
  needSpace t1 t2

def showFloat (f : Float) : String :=
  let s := toString f
  -- Lean prints 3.140000; trim trailing zeros like Lisp would
  if s.any (· == '.') then
    let t := (s.toList.reverse.dropWhile (· == '0')).reverse
    let t := if t.getLast? == some '.' then t ++ ['0'] else t
    String.mk t
  else s

def showLit : Lit → String
  | .nat n => toString n
  | .int i => toString i
  | .rat n d => s!"{n}/{d}"
  | .float f => showFloat f
  | .str s => s

partial def printTerm (c : Ctx) (t : Term) (prec : Nat := 127) : String :=
  match t with
  | .var x _ => x
  | .lit l _ => showLit l
  | .app o args _ _ =>
    let info := c.op o
    if info.retract.isSome && !c.showRetracts then printTerm c args[0]! 127
    else if info.isStandard then
      let nm := joinStd info.name
      if args.isEmpty then nm
      else nm ++ "(" ++ ",".intercalate (args.toList.map (printTerm c · 127)) ++ ")"
    else if args.isEmpty && info.name.length == 1 && info.name.head! != "_" then
      info.name.head!
    else if info.assoc && args.size > 2 then
      -- print as right-associated binary term
      printBin c o args prec
    else printMix c o args prec
where
  joinStd (nm : List String) : String := Id.run do
    let mut s := ""
    let mut prv : Option String := none
    for tok in nm do
      if let some p := prv then
        if needSpace p tok then s := s ++ " "
      s := s ++ tok
      prv := some tok
    return s
  printBin (c : Ctx) (o : OpId) (args : Array Term) (prec : Nat) : String :=
    -- a op (rest) with rest printed at 127 (same associative operator)
    let info := c.op o
    let rest := args.extract 1 args.size
    printForm c info #[Sum.inl args[0]!, Sum.inr rest] prec o
  printMix (c : Ctx) (o : OpId) (args : Array Term) (prec : Nat) : String :=
    printForm c (c.op o) (args.map Sum.inl) prec o
  printForm (c : Ctx) (info : OpInfo) (args : Array (Sum Term (Array Term))) (prec : Nat) (o : OpId) : String := Id.run do
    let parens := prec ≤ info.prec
    let mut s := if parens then "(" else ""
    let mut prv : Option String := none
    let mut i := 0
    for item in info.form do
      match item with
      | .arg p _ =>
        if let some pv := prv then
          if needSpaceBars pv "_" then s := s ++ " "
        prv := some "_"
        let a := args[i]?.getD (.inl default)
        i := i + 1
        match a with
        | .inl tm =>
          let sameAssoc := info.assoc && (match tm with
            | .app o' _ _ _ => c.sameOp o o'
            | _ => false)
          let sameSide := c.tidy && p == info.prec && (match tm with
            | .app o' _ _ _ => c.sameOp o o'
            | _ => false) && info.form.any (fun f => match f with
              | .arg q _ => q < info.prec
              | _ => false)
          s := s ++ printTerm c tm (if sameAssoc || sameSide then 127 else p)
        | .inr rest =>
          if rest.size == 1 then
            let tm := rest[0]!
            let sameAssoc := (match tm with
              | .app o' _ _ _ => c.sameOp o o'
              | _ => false)
            s := s ++ printTerm c tm (if sameAssoc then 127 else p)
          else s := s ++ printBin c o rest 127
      | .tok tk =>
        if let some pv := prv then
          if needSpaceBars pv tk then s := s ++ " "
        prv := some tk
        s := s ++ tk
    if parens then s := s ++ ")"
    return s

/-- A shorter version of a term for the list of rewrite steps: the value of
    a `memo` constant is shown by its name, and anything nested more than
    `depth` levels deep as `…`. -/
partial def abridge (names : List (Term × String)) (depth : Nat) (t : Term) : Term :=
  match t with
  | .app o args s nf =>
    match names.find? (fun p => Term.samePtr p.1 t) with
    | some (_, n) => .var n s
    | none =>
      if args.isEmpty then t
      else if depth == 0 then .var "…" s
      else .app o (args.map (abridge names (depth - 1))) s nf
  | t => t

/-- An equation as it would be written in a module. -/
def printRule (c : Ctx) (r : Rule) : String :=
  let lbl := match r.label with | some l => s!"[{l}] " | none => ""
  let l := printTerm c r.lhs
  let kw := if r.cond.isSome then "cq" else "eq"
  match r.rhs with
  | .builtin _ => s!"{lbl}bq {l} = (built in)"
  | .term t =>
    let cd := match r.cond with | some cd => " if " ++ printTerm c cd | none => ""
    s!"{lbl}{kw} {l} = {printTerm c t}{cd}"

end Obj3
