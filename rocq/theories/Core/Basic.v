(** Core data: sorts, operators, terms and (elaborated, flat) modules.

    This is the engine side of the port, a counterpart of
    [lean/Obj3/Core/Basic.lean]:

    - Terms are immutable.  Applications cache their lowest sort and a
      "known normal form" flag, which replaces the Lisp code's destructive
      [term$!replace] plus [reduced] marks.
    - Applications of associative operators are kept flattened (n-ary, at
      least two arguments), instead of right-associated binary terms plus
      A/AC "extensions" of rules.
    - Sorts and operators live in global tables ([Env]); a module records
      which of them are visible and its own subsort closure. *)

From Stdlib Require Import List String Ascii Bool Arith NArith ZArith SpecFloat.
From Obj3 Require Import Util.
Import ListNotations.
Local Open Scope string_scope.
Local Open Scope list_scope.
Local Open Scope nat_scope.

Definition SortId := nat.
Definition OpId := nat.

Record SortInfo := { so_name : string; so_module : string }.

(** Built-in constants, replacing the Lisp [bsort]s of the prelude.
    Floats are the standard library's specification floats, so arithmetic
    on them is an ordinary Rocq function. *)
Inductive Lit :=
| LNat (n : N)
| LInt (i : Z)
| LRat (num : Z) (den : N)
| LFloat (f : spec_float)
| LStr (s : string).          (* identifiers (ID and QID) *)

(** IEEE equality, except that NaN equals itself: this makes the test
    reflexive, which [phys_eq] below relies on. *)
Definition float_eqb (a b : spec_float) : bool :=
  match a, b with
  | S754_nan, S754_nan => true
  | _, _ => SFeqb a b
  end.

Definition lit_eqb (a b : Lit) : bool :=
  match a, b with
  | LNat a, LNat b => N.eqb a b
  | LInt a, LInt b => Z.eqb a b
  | LRat a b, LRat c d => Z.eqb a c && N.eqb b d
  | LFloat a, LFloat b => float_eqb a b
  | LStr a, LStr b => String.eqb a b
  | _, _ => false
  end.

Inductive Term :=
| TVar (name : string) (sort : SortId)
| TApp (op : OpId) (args : list Term) (sort : SortId) (nf : bool)
| TLit (l : Lit) (sort : SortId).

Definition term_dflt : Term := TVar "" 0.

Definition term_sort (t : Term) : SortId :=
  match t with TVar _ s | TApp _ _ s _ | TLit _ s => s end.

Definition is_var (t : Term) : bool :=
  match t with TVar _ _ => true | _ => false end.

Definition head_op (t : Term) : option OpId :=
  match t with TApp o _ _ _ => Some o | _ => None end.

Definition is_nf (t : Term) : bool :=
  match t with TApp _ _ _ nf => nf | _ => true end.

Definition mark_nf (t : Term) : Term :=
  match t with TApp o l s _ => TApp o l s true | _ => t end.

(** A shortcut for equality tests on shared terms.  Here it is constantly
    [false], which says nothing; extraction replaces it with OCaml's
    pointer equality.  That does not change any result, because it is only
    used as [phys_eq t u || test t u] with a reflexive [test] (see
    [eqv_refl] below and [eqAC_refl] in [Match.v]). *)
Definition phys_eq (a b : Term) : bool := false.

(** Structural equality, ignoring sorts of constants and applications and
    the normal-form flag. *)
Fixpoint eqv (t u : Term) {struct t} : bool :=
  phys_eq t u ||
  match t, u with
  | TVar a s, TVar b s' => String.eqb a b && Nat.eqb s s'
  | TLit a _, TLit b _ => lit_eqb a b
  | TApp o l _ _, TApp o' l' _ _ => Nat.eqb o o' && list_eqb eqv l l'
  | _, _ => false
  end.

(** Variables in order of first occurrence. *)
Fixpoint term_vars_acc (t : Term) (acc : list (string * SortId)) : list (string * SortId) :=
  match t with
  | TVar n s => if existsb (fun p => String.eqb (fst p) n) acc then acc else acc ++ [(n, s)]
  | TApp _ l _ _ => fold_left (fun acc a => term_vars_acc a acc) l acc
  | TLit _ _ => acc
  end.
Definition term_vars (t : Term) : list (string * SortId) := term_vars_acc t [].

(** Items of an operator's mixfix form. *)
Inductive FormItem :=
| FTok (s : string)
| FArg (prec : nat) (sort : SortId).

Record OpInfo := {
  op_name : list string;         (* e.g. ["_"; "+"; "_"], ["s"; "_"], ["f"] *)
  op_key : string;               (* name tokens joined, indexes families *)
  op_arity : list SortId;
  op_coarity : SortId;
  op_module : string;
  op_prec : nat;
  op_form : list FormItem;
  op_standard : bool;            (* prefix syntax f(x, y) *)
  op_assoc : bool;
  op_comm : bool;
  op_idem : bool;
  op_id : option Term;           (* identity element *)
  op_idr : bool;                 (* identity rules only ([idr:]) *)
  op_strat : option (list nat);  (* evaluation strategy *)
  op_memo : bool;
  op_ite : bool;                 (* the polymorphic if_then_else_fi *)
  op_retract : option (SortId * SortId);
  (** in a module instance, a theory operator mapped by a view to a term
      over the actual module: parameter variables and the target term *)
  op_alias : option (list string * Term)
}.

Definition op_dflt : OpInfo := {|
  op_name := []; op_key := ""; op_arity := []; op_coarity := 0; op_module := "";
  op_prec := 0; op_form := []; op_standard := false; op_assoc := false;
  op_comm := false; op_idem := false; op_id := None; op_idr := false;
  op_strat := None; op_memo := false; op_ite := false; op_retract := None;
  op_alias := None |}.

(** How the right side of a rule is computed. *)
Inductive Rhs :=
| RTerm (t : Term)
| RBuiltin (name : string).

Inductive RuleKind := KPlain | KIdent | KIdem | KCompl.
Definition kind_eqb (a b : RuleKind) : bool :=
  match a, b with
  | KPlain, KPlain | KIdent, KIdent | KIdem, KIdem | KCompl, KCompl => true
  | _, _ => false
  end.

Record Rule := {
  r_lhs : Term;
  r_rhs : Rhs;
  r_cond : option Term;
  r_label : option string;
  (** Identity substitutions this rule must not be applied with
      ([rule$id_condition]): bindings of variables to identities. *)
  r_idcond : list (list (string * Term));
  r_kind : RuleKind;
  r_origin : string;             (* module that declared the rule *)
  r_uid : nat                    (* 0: not numbered yet *)
}.

Definition is_builtin (r : Rule) : bool :=
  match r_rhs r with RBuiltin _ => true | RTerm _ => false end.

Record Module_ := {
  m_name : string;
  m_kind : string;                          (* "obj" or "th" *)
  m_sorts : list SortId;
  m_subs : list (SortId * SortId);
  m_le : NM.t (NM.t unit);                  (* closure: sort to sorts above *)
  m_comp : NM.t nat;                        (* connected components *)
  m_ops : list OpId;
  m_vars : SM.t SortId;
  m_rules : list Rule;
  (** numbered rules by the key of the head operator of their left side *)
  m_rule_idx : SM.t (list (nat * Rule));
  m_ops_by_name : SM.t (list OpId);
  m_imports : list (string * string);       (* (mode, module name) *)
  (** parse dictionary: first token (antefix) or second token (latefix)
      to the most general operators with that token *)
  m_parse_dict : SM.t (list OpId);
  m_juxt : list OpId;
  m_builtins : list string;                 (* built-in sorts available *)
  m_principal : option SortId
}.

Definition empty_module (name kind : string) : Module_ := {|
  m_name := name; m_kind := kind; m_sorts := []; m_subs := [];
  m_le := NM.empty _; m_comp := NM.empty _; m_ops := []; m_vars := SM.empty _;
  m_rules := []; m_rule_idx := SM.empty _; m_ops_by_name := SM.empty _;
  m_imports := []; m_parse_dict := SM.empty _; m_juxt := []; m_builtins := [];
  m_principal := None |}.

Record Env := {
  e_sorts : NM.t SortInfo;
  e_nsorts : nat;                           (* next free sort id *)
  e_ops : NM.t OpInfo;
  e_nops : nat;                             (* next free operator id *)
  e_modules : SM.t Module_;
  e_universal : SortId;
  e_builtin_sorts : SM.t SortId
}.

Definition empty_env : Env := {|
  e_sorts := NM.empty _; e_nsorts := 0; e_ops := NM.empty _; e_nops := 0;
  e_modules := SM.empty _; e_universal := 0; e_builtin_sorts := SM.empty _ |}.

Definition env_sort (e : Env) (s : SortId) : SortInfo :=
  opt_default {| so_name := ""; so_module := "" |} (nm_get s (e_sorts e)).
Definition env_op (e : Env) (o : OpId) : OpInfo := opt_default op_dflt (nm_get o (e_ops e)).

(** Everything the engine needs to look at while reducing in a module. *)
Record Ctx := {
  c_env : Env;
  c_mod : Module_;
  (** overloaded versions of each operator, and the rules for it, worked
      out once before a reduction (see [prepare] in [Rewrite.v]) *)
  c_fam : NM.t (list OpId);
  c_rules_of : NM.t (list (nat * Rule))
}.

Definition mk_ctx (e : Env) (m : Module_) : Ctx :=
  {| c_env := e; c_mod := m; c_fam := NM.empty _; c_rules_of := NM.empty _ |}.

Definition c_op (c : Ctx) (o : OpId) : OpInfo := env_op (c_env c) o.
Definition sort_name (c : Ctx) (s : SortId) : string := so_name (env_sort (c_env c) s).

(** Subsort test; [Universal] is above everything. *)
Definition c_le (c : Ctx) (a b : SortId) : bool :=
  Nat.eqb a b || Nat.eqb b (e_universal (c_env c)) ||
  match nm_get a (m_le (c_mod c)) with
  | Some ups => NM.mem b ups
  | None => false
  end.

(** Pointwise subsort test on argument lists of the same length. *)
Definition le_all (c : Ctx) (l l' : list SortId) : bool := all2 (c_le c) l l'.

Definition same_comp (c : Ctx) (a b : SortId) : bool :=
  Nat.eqb a b || Nat.eqb a (e_universal (c_env c)) || Nat.eqb b (e_universal (c_env c)) ||
  match nm_get a (m_comp (c_mod c)), nm_get b (m_comp (c_mod c)) with
  | Some x, Some y => Nat.eqb x y
  | _, _ => false
  end.

Definition family (c : Ctx) (o : OpId) : list OpId := opt_default [] (nm_get o (c_fam c)).

(** Two operators are "the same" (subsort-overloaded instances of one
    operator) when they have the same name, the same number of arguments
    and coarities in the same connected component. *)
Definition same_op (c : Ctx) (o1 o2 : OpId) : bool :=
  Nat.eqb o1 o2 ||
  let f1 := family c o1 in
  (* decided by the table only if both operators belong to the module *)
  if negb (is_nil f1) && negb (is_nil (family c o2)) then nat_mem o2 f1 else
  let a := c_op c o1 in
  let b := c_op c o2 in
  String.eqb (op_key a) (op_key b) &&
  Nat.eqb (List.length (op_arity a)) (List.length (op_arity b)) &&
  is_none (op_retract a) && is_none (op_retract b) &&
  same_comp c (op_coarity a) (op_coarity b) &&
  all2 (same_comp c) (op_arity a) (op_arity b).

(** Least upper bound of two sorts if there is a unique minimal one. *)
Definition lub (c : Ctx) (a b : SortId) : option SortId :=
  if c_le c a b then Some b
  else if c_le c b a then Some a
  else
    let ups := filter (fun s => c_le c a s && c_le c b s) (m_sorts (c_mod c)) in
    match filter (fun s => forallb (fun s' => Nat.eqb s' s || negb (c_le c s' s)) ups) ups with
    | [s] => Some s
    | _ => None
    end.

(** Overloaded versions of [o] visible in the module (same family). *)
Definition overloads (c : Ctx) (o : OpId) : list OpId :=
  match family c o with
  | [] =>
      match sm_get (op_key (c_op c o)) (m_ops_by_name (c_mod c)) with
      | Some os => filter (same_op c o) os
      | None => [o]
      end
  | f => f
  end.

(** Pick the lowest overloaded operator applicable to the argument sorts
    ([operator_table$lowest_operator]). *)
Definition lowest_op (c : Ctx) (o : OpId) (sorts : list SortId) : OpId :=
  if is_some (op_alias (c_op c o)) then o else
  let applicable o' :=
    let ar := op_arity (c_op c o') in
    Nat.eqb (List.length ar) (List.length sorts) && le_all c sorts ar in
  match filter applicable (overloads c o) with
  | [] => o
  | (first :: _) as cands =>
      fold_left (fun best o' =>
        let ib := c_op c best in
        let i' := c_op c o' in
        let cb := op_coarity ib in
        let co := op_coarity i' in
        if Nat.eqb co cb then
          (* prefer the one with smaller arity *)
          if le_all c (op_arity i') (op_arity ib) then o' else best
        else if c_le c co cb then o' else best) cands first
  end.

(** Sort of an application, taking care of [if_then_else_fi]. *)
Definition poly_sort (c : Ctx) (info : OpInfo) (args : list Term) : SortId :=
  if op_ite info then
    match args with
    | [_; a; b] => opt_default (e_universal (c_env c)) (lub c (term_sort a) (term_sort b))
    | _ => op_coarity info
    end
  else op_coarity info.

(** Application of an associative operator to flattened arguments: the
    operator and sort are found by folding from the right. *)
Definition mk_flat (c : Ctx) (o : OpId) (flat : list Term) : Term :=
  match rev flat with
  | [] => TApp o [] (op_coarity (c_op c o)) false
  | [t] => t
  | t :: before =>
      let '(o', s) := fold_left (fun '(_, s) a =>
          let o' := lowest_op c o [term_sort a; s] in
          (o', op_coarity (c_op c o'))) before (o, term_sort t) in
      TApp o' flat s false
  end.

(** Smart constructor: flattens associative operators and selects the
    lowest overloaded operator ([term$!update_lowest_parse_on_top]). *)
Definition mk_app (c : Ctx) (o : OpId) (args : list Term) : Term :=
  if op_assoc (c_op c o) && (2 <=? List.length args) then
    mk_flat c o (flat_map (fun a =>
      match a with
      | TApp o' l _ _ => if same_op c o o' && op_assoc (c_op c o') then l else [a]
      | _ => [a]
      end) args)
  else
    let o' := lowest_op c o (map term_sort args) in
    TApp o' args (poly_sort c (c_op c o') args) false.

(** The term for a group of arguments of an associative operator. *)
Definition mk_group (c : Ctx) (o : OpId) (grp : list Term) : Term :=
  match grp with [t] => t | _ => mk_app c o grp end.

(** Arguments of [t] under the associative operator [o] (flattened). *)
Definition assoc_args (c : Ctx) (o : OpId) (t : Term) : list Term :=
  match t with
  | TApp o' ((_ :: _ :: _) as l) _ _ => if same_op c o o' then l else [t]
  | _ => [t]
  end.

Definition Subst := list (string * Term).

Fixpoint assoc_str {A} (x : string) (l : list (string * A)) : option A :=
  match l with
  | [] => None
  | (y, a) :: l => if String.eqb y x then Some a else assoc_str x l
  end.

Definition slookup (sb : Subst) (x : string) : option Term := assoc_str x sb.

(** Apply a substitution, rebuilding with the smart constructor so that
    sorts and flattening are recomputed ([substitution$image]). *)
Fixpoint subst_apply (c : Ctx) (sb : Subst) (t : Term) : Term :=
  match t with
  | TVar x _ => opt_default t (slookup sb x)
  | TApp o l _ _ => mk_app c o (map (subst_apply c sb) l)
  | TLit _ _ => t
  end.

(** * Induction on terms, and reflexivity of the equality tests *)

Section TermInd.
  Variable P : Term -> Prop.
  Hypothesis Hvar : forall x s, P (TVar x s).
  Hypothesis Happ : forall o l s nf, Forall P l -> P (TApp o l s nf).
  Hypothesis Hlit : forall l s, P (TLit l s).

  Fixpoint term_ind' (t : Term) : P t :=
    match t with
    | TVar x s => Hvar x s
    | TApp o l s nf => Happ o l s nf
        ((fix go l : Forall P l :=
            match l with
            | [] => Forall_nil _
            | a :: l => Forall_cons _ (term_ind' a) (go l)
            end) l)
    | TLit l s => Hlit l s
    end.
End TermInd.

Lemma float_eqb_refl f : float_eqb f f = true.
Proof.
  destruct f as [s|s| |s m e]; try reflexivity; try (destruct s; reflexivity).
  cbn. unfold SFeqb, SFcompare.
  destruct s; rewrite Z.compare_refl, Pos.compare_cont_refl; reflexivity.
Qed.

Lemma lit_eqb_refl l : lit_eqb l l = true.
Proof.
  destruct l; cbn; rewrite ?N.eqb_refl, ?Z.eqb_refl, ?String.eqb_refl; auto using float_eqb_refl.
Qed.

Lemma eqv_refl t : eqv t t = true.
Proof.
  induction t as [x s|o l s nf IH|l s] using term_ind'; cbn.
  - now rewrite String.eqb_refl, Nat.eqb_refl.
  - rewrite Nat.eqb_refl; cbn.
    induction IH as [|a l Ha _ IHl]; cbn; [reflexivity|now rewrite Ha].
  - apply lit_eqb_refl.
Qed.
