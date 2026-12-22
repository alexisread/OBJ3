(** Turning the rewrite engine's recorded steps into a certificate for the
    checker in [Cert/Logic.v].

    Sorts are erased and operators are named by their token name and arity,
    so overloads that share both are identified.  Steps made by built-in
    operations (arithmetic, [==], retracts) become ground equations that
    the certificate lists as trusted.  A mistake here only makes [check]
    reject; it cannot make a wrong derivation pass. *)

From Stdlib Require Import List String Bool Arith.
From Obj3 Require Import Util Core.Basic Core.Rewrite Front.Print.
From Obj3 Require Cert.Logic.
Import Cert.Logic (T, Var, App, Eqn, Sig, CStep, CondCert, Cert).
Import ListNotations.
Local Open Scope string_scope.
Local Open Scope list_scope.
Local Open Scope nat_scope.

Definition cert_key (c : Ctx) (o : OpId) : string :=
  let i := c_op c o in join "" (op_name i) ++ "/" ++ show_nat (List.length (op_arity i)).

Fixpoint to_T (c : Ctx) (t : Term) : T :=
  match t with
  | TVar x _ => Var x
  | TLit l _ => App ("lit:" ++ show_lit l) []
  | TApp o l _ _ => App (cert_key c o) (map (to_T c) l)
  end.

Definition cert_sig (c : Ctx) : Sig :=
  let keys (p : OpInfo -> bool) := fold_left (fun m o =>
    if p (c_op c o) then SM.add (cert_key c o) tt m else m) (m_ops (c_mod c)) (SM.empty _) in
  let a := keys op_assoc in
  let cm := keys op_comm in
  {| Logic.sassoc := fun k => SM.mem k a; Logic.scomm := fun k => SM.mem k cm |}.

Definition true_T : T := App "true/0" [].

(** A built-in rule has no equation of its own (its uses are trusted
    ground equations), only a trivial one to keep the numbering. *)
Definition rule_eqn (c : Ctx) (r : Rule) : Eqn :=
  let l := to_T c (r_lhs r) in
  match r_rhs r with
  | RTerm t => {| Logic.lhs := l; Logic.rhs := to_T c t;
                  Logic.conds := match r_cond r with
                                 | Some cd => [(to_T c cd, true_T)]
                                 | None => []
                                 end |}
  | RBuiltin _ => {| Logic.lhs := l; Logic.rhs := l; Logic.conds := [] |}
  end.

(** The trusted equations so far, latest first, and the number of the next
    one. *)
Definition Trusted := (list Eqn * nat)%type.

(** Convert one engine step.  The engine records the position of each step
    and the node it put there, so the certificate follows the engine's own
    term exactly. *)
Definition export_step (c : Ctx) (tr : Trusted) (st : Step) : CStep * Trusted :=
  let ts := map (to_T c) in
  let '(rule, sb, tr) :=
    if st_builtin st then
      let e := {| Logic.lhs := to_T c (st_redex st); Logic.rhs := to_T c (st_contractum st);
                  Logic.conds := [] |} in
      (snd tr, [], (e :: fst tr, S (snd tr)))
    else (st_rule st, map (fun '(x, t) => (x, to_T c t)) (st_subst st), tr) in
  let comm := match st_redex st with TApp o _ _ _ => op_comm (c_op c o) | _ => false end in
  let '(before, after) :=
    if comm then ([], ts (st_before st ++ st_after st)) else (ts (st_before st), ts (st_after st)) in
  ({| Logic.cs_rule := rule; Logic.cs_subst := sb; Logic.cs_path := st_path st;
      Logic.cs_before := before; Logic.cs_after := after; Logic.cs_conds := st_conds st;
      Logic.cs_node := Some (to_T c (st_node st)) |}, tr).

(** Convert a sequence of steps from [cur]; also returns the term reached.
    Whether the steps are right is for [check] to say. *)
Definition export_seq (c : Ctx) (cur : T) (steps : list Step) (tr : Trusted)
    : list CStep * T * Trusted :=
  let '(acc, cur, tr) := fold_left (fun '(acc, cur, tr) st =>
    let '(cs, tr) := export_step c tr st in
    (cs :: acc, Logic.replace_at cur (Logic.cs_path cs) (to_T c (st_node st)), tr))
    steps ([], cur, tr) in
  (rev' acc, cur, tr).

(** Build a certificate for [start -->* result] from the engine state, or
    an error message. *)
Definition export_cert (c : Ctx) (start result : Term) (rs : RState)
    : string + (Sig * list Eqn * Cert) :=
  let S := cert_sig c in
  let E := map (rule_eqn c) (m_rules (c_mod c)) in
  let '(conds, tr) := fold_left (fun '(acc, tr) cr =>
    let '(sts, _, tr) := export_seq c (to_T c (cr_start cr)) (cr_steps cr) tr in
    ({| Logic.cc_lhs := to_T c (cr_start cr); Logic.cc_rhs := to_T c (cr_result cr);
        Logic.cc_steps := sts |} :: acc, tr)) (rev' (rs_conds rs)) ([], ([], List.length E)) in
  let '(main, fin, tr) := export_seq c (to_T c start) (rev' (rs_steps rs)) tr in
  if Logic.same S fin (to_T c result) then
    inr (S, E, {| Logic.c_trusted := rev' (fst tr); Logic.c_conds := rev' conds;
                  Logic.c_start := to_T c start; Logic.c_result := to_T c result;
                  Logic.c_steps := main |})
  else inl ("replay ends at " ++ Logic.key_of (Logic.canon S fin) ++ ", engine at " ++
            Logic.key_of (Logic.canon S (to_T c result)))%string.
