(** Native built-in equations.

    The Lisp prelude uses [bq] equations whose right sides are Lisp code.
    None of the examples defines its own, so they are frozen into this
    table of Rocq functions, keyed by [MODULE:operator].  The prelude file
    is still read as written; only the Lisp right sides are replaced. *)

From Stdlib Require Import List String Bool Arith NArith ZArith SpecFloat.
From Obj3 Require Import Util Core.Basic Core.Rewrite Front.Float Front.Print.
Import ListNotations.
Local Open Scope string_scope.
Local Open Scope list_scope.
Local Open Scope Z_scope.

Notation "'do' x <- m ; k" := (match m with Some x => k | None => None end)
  (at level 200, x pattern, right associativity).

Definition mk_bool (c : Ctx) (b : bool) : option Term :=
  let nm := if b then "true" else "false" in
  do o <- find (fun o => String.eqb (op_module (c_op c o)) "TRUTH-VALUE" && is_nil (op_arity (c_op c o)))
               (opt_default [] (sm_get nm (m_ops_by_name (c_mod c))));
  Some (TApp o [] (op_coarity (c_op c o)) true).

Definition bsort (c : Ctx) (n : string) : SortId :=
  opt_default 0%nat (sm_get n (e_builtin_sorts (c_env c))).

Definition mk_int (c : Ctx) (i : Z) : Term :=
  match i with
  | Z0 => TLit (LNat 0) (bsort c "Zero")
  | Zpos p => TLit (LNat (Npos p)) (bsort c "NzNat")
  | Zneg _ => TLit (LInt i) (bsort c "NzInt")
  end.

(** Rationals as numerator and (positive) denominator. *)
Definition Rat := (Z * Z)%type.

Definition mk_rat (c : Ctx) (r : Rat) : Term :=
  let '(num, den) := r in
  let g := Z.gcd num den in
  let num := num / g in
  let den := den / g in
  if den =? 1 then mk_int c num else TLit (LRat num (Z.to_N den)) (bsort c "NzRat").

Definition get_rat (t : Term) : option Rat :=
  match t with
  | TLit (LNat n) _ => Some (Z.of_N n, 1)
  | TLit (LInt i) _ => Some (i, 1)
  | TLit (LRat n d) _ => Some (n, Z.of_N d)
  | _ => None
  end.

Definition get_int (t : Term) : option Z :=
  do (n, d) <- get_rat t; if d =? 1 then Some n else None.

Definition get_float (t : Term) : option spec_float :=
  match t with TLit (LFloat f) _ => Some f | _ => None end.

Definition mk_float (c : Ctx) (f : spec_float) : Term := TLit (LFloat f) (bsort c "Float").

Definition rat_add (a b : Rat) : Rat := (fst a * snd b + fst b * snd a, snd a * snd b).
Definition rat_mul (a b : Rat) : Rat := (fst a * fst b, snd a * snd b).
Definition rat_ltb (a b : Rat) : bool := fst a * snd b <? fst b * snd a.
Definition rat_leb (a b : Rat) : bool := fst a * snd b <=? fst b * snd a.

(** Built-ins by the number and type of their arguments. *)
Definition op1 {A} (get : Term -> option A) (f : Ctx -> A -> option Term) : BuiltinFn :=
  fun c vs => match vs with
              | [a] => do a <- get a; f c a
              | _ => None
              end.
Definition op2 {A} (get : Term -> option A) (f : Ctx -> A -> A -> option Term) : BuiltinFn :=
  fun c vs => match vs with
              | [a; b] => do a <- get a; do b <- get b; f c a b
              | _ => None
              end.

Definition arith2 (f : Rat -> Rat -> Rat) := op2 get_rat (fun c a b => Some (mk_rat c (f a b))).
Definition cmp2 (f : Rat -> Rat -> bool) := op2 get_rat (fun c a b => mk_bool c (f a b)).
Definition int2 (f : Z -> Z -> option Z) := op2 get_int (fun c a b => option_map (mk_int c) (f a b)).
Definition int1 (f : Z -> Z) := op1 get_int (fun c a => Some (mk_int c (f a))).
Definition flt1 (f : spec_float -> spec_float) := op1 get_float (fun c a => Some (mk_float c (f a))).
Definition flt2 (f : spec_float -> spec_float -> spec_float) :=
  op2 get_float (fun c a b => Some (mk_float c (f a b))).
Definition flt_cmp (f : spec_float -> spec_float -> bool) :=
  op2 get_float (fun c a b => mk_bool c (f a b)).

Definition rat_neg := op1 get_rat (fun c a => Some (mk_rat c (- fst a, snd a))).
(** Lisp [truncate] (round toward zero) and [rem]. *)
Definition int_quo := int2 (fun a b => if b =? 0 then None else Some (Z.quot a b)).
Definition int_rem := int2 (fun a b => if b =? 0 then None else Some (Z.rem a b)).
Definition int_divides :=
  op2 get_int (fun c a b => if a =? 0 then None else mk_bool c (Z.rem b a =? 0)).

Definition rat_div := op2 get_rat (fun c a b =>
  let '(x, y) := b in
  if x =? 0 then None else
  let num := fst a * y in
  let den := snd a * x in
  Some (mk_rat c (if den <? 0 then (- num, - den) else (num, den)))).

Definition rat_rem := op2 get_rat (fun c a b =>
  let '(x, y) := b in
  if x =? 0 then None else
  let q := Z.quot (fst a * y) (snd a * x) in
  Some (mk_rat c (rat_add a (- (q * x), y)))).

(** A total order on terms, used to compare modulo commutativity. *)
Definition lit_key (l : Lit) : string :=
  match l with
  | LNat _ => "n" | LInt _ => "i" | LRat _ _ => "r" | LFloat _ => "f" | LStr _ => "s"
  end ++ show_lit l.

Fixpoint cmp_term (t u : Term) {struct t} : comparison :=
  match t, u with
  | TVar a _, TVar b _ => String.compare a b
  | TVar _ _, _ => Lt
  | _, TVar _ _ => Gt
  | TLit a _, TLit b _ => String.compare (lit_key a) (lit_key b)
  | TLit _ _, _ => Lt
  | _, TLit _ _ => Gt
  | TApp o l _ _, TApp o' l' _ _ =>
      match Nat.compare o o' with
      | Eq =>
          match Nat.compare (List.length l) (List.length l') with
          | Eq => (fix go (l l' : list Term) : comparison :=
                     match l, l' with
                     | a :: l, b :: l' => match cmp_term a b with
                                          | Eq => go l l'
                                          | r => r
                                          end
                     | _, _ => Eq
                     end) l l'
          | r => r
          end
      | r => r
      end
  end.

(** Canonical form modulo AC: flattened (already) with the arguments of
    commutative operators sorted.  Overloaded operators are identified by
    their most general instance. *)
Fixpoint canon (c : Ctx) (t : Term) : Term :=
  match t with
  | TApp o l s _ =>
      let l' := map (canon c) l in
      let o' := fold_left (fun best x =>
        if c_le c (op_coarity (c_op c best)) (op_coarity (c_op c x)) then x else best)
        (overloads c o) o in
      TApp o' (if op_comm (c_op c o)
               then msort (fun a b => match cmp_term a b with Gt => false | _ => true end) l'
               else l') s true
  | _ => t
  end.

(** The test behind [==] ([term$equational_equal]) and, up to renaming of
    overloaded operators, [===] ([term$similar]). *)
Definition eq_mod_ac (c : Ctx) (a b : Term) : bool := eqv (canon c a) (canon c b).

Definition term_eq (positive : bool) : BuiltinFn :=
  op2 Some (fun c a b => mk_bool c (Bool.eqb positive (eq_mod_ac c a b))).

Definition str_lt : BuiltinFn := fun c vs =>
  match vs with
  | [TLit (LStr a) _; TLit (LStr b) _] => mk_bool c (String.ltb a b)
  | _ => None
  end.

(** 3.141592653589793 *)
Definition float_pi : spec_float := float_of 7074237752028440 (-51).

Definition rat_order (m : string) : list (string * BuiltinFn) := [
  (m ++ ":_<_", cmp2 rat_ltb);
  (m ++ ":_<=_", cmp2 rat_leb);
  (m ++ ":_>_", cmp2 (fun a b => rat_ltb b a));
  (m ++ ":_>=_", cmp2 (fun a b => rat_leb b a))]%string.

Definition table (fx : FloatExt) : list (string * BuiltinFn) :=
  [ ("NZNAT:_+_", arith2 rat_add);
    ("NZNAT:d", int2 (fun a b => Some (if a =? b then 1 else Z.abs (a - b))));
    ("NZNAT:_*_", arith2 rat_mul);
    ("NZNAT:quot", int2 (fun a b => Some (if b <? a then Z.quot a b else 1)));
    ("NZNAT:s_", int1 (fun a => a + 1)) ] ++ rat_order "NZNAT" ++
  [ ("NAT:sd", int2 (fun a b => Some (Z.abs (a - b))));
    ("NAT:_quo_", int_quo);
    ("NAT:_rem_", int_rem);
    ("NAT:_divides_", int_divides);
    ("NAT:p_", int1 (fun a => a - 1)) ] ++
  [ ("INT:-_", rat_neg);
    ("INT:_+_", arith2 rat_add);
    ("INT:_*_", arith2 rat_mul);
    ("INT:_quo_", int_quo);
    ("INT:_rem_", int_rem);
    ("INT:_divides_", int_divides) ] ++ rat_order "INT" ++
  [ ("RAT:-_", rat_neg);
    ("RAT:_+_", arith2 rat_add);
    ("RAT:_*_", arith2 rat_mul);
    ("RAT:_/_", rat_div);
    ("RAT:_rem_", rat_rem) ] ++ rat_order "RAT" ++
  [ ("TRUTH:_==_", term_eq true);
    ("TRUTH:_=/=_", term_eq false);
    ("IDENTICAL:_===_", term_eq true);
    ("IDENTICAL:_=/==_", term_eq false);
    ("ID:_<_", str_lt);
    ("QIDL:_<_", str_lt);
    ("FLOAT:_+_", flt2 fadd);
    ("FLOAT:-_", flt1 SFopp);
    ("FLOAT:_-_", flt2 fsub);
    ("FLOAT:_*_", flt2 fmul);
    ("FLOAT:_/_", flt2 fdiv);
    ("FLOAT:exp", flt1 (fx_exp fx));
    ("FLOAT:log", flt1 (fx_log fx));
    ("FLOAT:sqrt", flt1 fsqrt);
    ("FLOAT:abs", flt1 SFabs);
    ("FLOAT:sin", flt1 (fx_sin fx));
    ("FLOAT:cos", flt1 (fx_cos fx));
    ("FLOAT:atan", flt1 (fx_atan fx));
    ("FLOAT:pi", fun c _ => Some (mk_float c float_pi));
    ("FLOAT:_<_", flt_cmp SFltb);
    ("FLOAT:_<=_", flt_cmp SFleb);
    ("FLOAT:_>_", flt_cmp (fun a b => SFltb b a));
    ("FLOAT:_>=_", flt_cmp (fun a b => SFleb b a)) ].

Definition table_map (fx : FloatExt) : SM.t BuiltinFn :=
  fold_right (fun '(k, f) m => SM.add k f m) (SM.empty _) (table fx).
