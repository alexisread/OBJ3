(** A small, proven checker for rewrite certificates.

    The logic is sort-erased equational logic modulo associativity and
    commutativity.  Terms are variadic: an application of an associative
    operator may have any number of arguments and stands for the
    right-nested binary term.  [Derives S E t u] says that [t = u] follows
    from the equations [E], where the operators marked associative in [S]
    may be flattened and those marked commutative may have their arguments
    permuted.

    The checker ([check]) replays a certificate: a list of rewrite steps,
    each naming an equation, a substitution, a position and, for steps
    inside an associative operator, the arguments around the redex.  The
    redex and the replacement are compared with the equation instance
    through canonical forms (flattened, arguments of commutative operators
    sorted), and [check_sound] proves that every accepted certificate
    denotes a derivation.  Nothing in the rewrite engine has to be trusted
    for this: a wrong certificate is rejected. *)

From Stdlib Require Import List String Bool Arith Permutation.
From Obj3 Require Import Util.
Import ListNotations.
Local Open Scope string_scope.
Local Open Scope list_scope.
Local Open Scope nat_scope.

Inductive T :=
| Var (x : string)
| App (f : string) (args : list T).

Section TInd.
  Variable P : T -> Prop.
  Hypothesis Hvar : forall x, P (Var x).
  Hypothesis Happ : forall f l, Forall P l -> P (App f l).

  Fixpoint T_ind' (t : T) : P t :=
    match t with
    | Var x => Hvar x
    | App f l => Happ f l
        ((fix go l : Forall P l :=
            match l with
            | [] => Forall_nil _
            | a :: l => Forall_cons _ (T_ind' a) (go l)
            end) l)
    end.
End TInd.

Fixpoint T_eqb (a b : T) {struct a} : bool :=
  match a, b with
  | Var x, Var y => String.eqb x y
  | App f l, App g l' => String.eqb f g && list_eqb T_eqb l l'
  | _, _ => false
  end.

Lemma T_eqb_eq a b : T_eqb a b = true -> a = b.
Proof.
  revert b; induction a as [x|f l IH] using T_ind'; intros [y|g l']; cbn; try discriminate.
  - now intros ->%String.eqb_eq.
  - intros [->%String.eqb_eq H]%andb_true_iff; f_equal.
    revert l' H; induction IH as [|a l Ha _ IHl]; intros [|b l']; cbn; try discriminate; auto.
    intros [H1 H2]%andb_true_iff; f_equal; auto.
Qed.

Definition TSubst := list (string * T).

Fixpoint lookup (sb : TSubst) (x : string) : option T :=
  match sb with
  | [] => None
  | (y, t) :: sb => if String.eqb y x then Some t else lookup sb x
  end.

Fixpoint subst (sb : TSubst) (t : T) : T :=
  match t with
  | Var x => opt_default t (lookup sb x)
  | App f l => App f (map (subst sb) l)
  end.

(** An equation [lhs = rhs if c1 /\ ... /\ cn], each condition a pair of
    terms that must be provably equal. *)
Record Eqn := { lhs : T; rhs : T; conds : list (T * T) }.

Record Sig := { sassoc : string -> bool; scomm : string -> bool }.

Inductive Derives (S : Sig) (E : list Eqn) : T -> T -> Prop :=
| d_refl t : Derives S E t t
| d_symm a b : Derives S E a b -> Derives S E b a
| d_trans a b c : Derives S E a b -> Derives S E b c -> Derives S E a c
| d_cong f xs ys a b :
    Derives S E a b -> Derives S E (App f (xs ++ a :: ys)) (App f (xs ++ b :: ys))
| d_inst e sb : In e E ->
    (forall c, In c (conds e) -> Derives S E (subst sb (fst c)) (subst sb (snd c))) ->
    Derives S E (subst sb (lhs e)) (subst sb (rhs e))
| d_perm f l l' : scomm S f = true -> Permutation l l' -> Derives S E (App f l) (App f l')
| d_flat f xs ys zs : sassoc S f = true -> 2 <= List.length ys ->
    Derives S E (App f (xs ++ App f ys :: zs)) (App f (xs ++ ys ++ zs)).

(** * Canonical forms *)

Fixpoint key_of (t : T) : string :=
  match t with
  | Var x => "?" ++ x
  | App f l => "(" ++ f ++ String.concat "" (map (fun a => " " ++ key_of a) l) ++ ")"
  end%string.

(** Sort by key; the keys are computed once. *)
Definition sort_terms (l : list T) : list T :=
  map snd (msort (fun a b => String.leb (fst a) (fst b)) (map (fun a => (key_of a, a)) l)).

Definition flat_args (f : string) (t : T) : list T :=
  match t with
  | App g l => if String.eqb g f && (2 <=? List.length l) then l else [t]
  | Var _ => [t]
  end.
Definition flatten (f : string) (l : list T) : list T := flat_map (flat_args f) l.

Definition norm (S : Sig) (f : string) (l : list T) : T :=
  let l := if sassoc S f then flatten f l else l in
  App f (if scomm S f then sort_terms l else l).

Fixpoint canon (S : Sig) (t : T) : T :=
  match t with
  | Var _ => t
  | App f l => norm S f (map (canon S) l)
  end.

Definition same (S : Sig) (a b : T) : bool := T_eqb (canon S a) (canon S b).

(** ** Sorting permutes *)

Section SortPerm.
  Context {A : Type} (le : A -> A -> bool).

  Lemma merge_perm l1 l2 : Permutation (l1 ++ l2) (merge le l1 l2).
  Proof.
    revert l2; induction l1 as [|x l1 IH1]; intros l2; [reflexivity|].
    induction l2 as [|y l2 IH2]; cbn.
    - now rewrite app_nil_r.
    - destruct (le x y).
      + cbn; constructor; apply IH1.
      + etransitivity; [symmetry; apply (Permutation_middle (x :: l1) l2 y)|].
        constructor; apply IH2.
  Qed.

  Definition stack_elems (st : list (option (list A))) : list A :=
    flat_map (fun o => match o with Some r => r | None => [] end) st.

  Lemma push_run_perm run st : Permutation (run ++ stack_elems st) (stack_elems (push_run le run st)).
  Proof.
    revert run; induction st as [|[r|] st IH]; intros run; cbn; try reflexivity.
    rewrite <- IH, <- merge_perm, app_assoc.
    apply Permutation_app_tail, Permutation_app_comm.
  Qed.

  Lemma flatten_runs_perm st acc : Permutation (acc ++ stack_elems st) (flatten_runs le acc st).
  Proof.
    revert acc; induction st as [|[r|] st IH]; intros acc; cbn; auto.
    - now rewrite app_nil_r.
    - rewrite <- IH, <- merge_perm, app_assoc.
      apply Permutation_app_tail, Permutation_app_comm.
  Qed.

  Lemma msort_perm l : Permutation l (msort le l).
  Proof.
    unfold msort; rewrite <- flatten_runs_perm; cbn.
    enough (H : forall st, Permutation (l ++ stack_elems st)
                  (stack_elems (fold_left (fun st x => push_run le [x] st) l st))).
    { specialize (H []); cbn in H; now rewrite app_nil_r in H. }
    induction l as [|x l IH]; intros st; cbn; [reflexivity|].
    rewrite <- IH, <- push_run_perm; cbn; apply Permutation_middle.
  Qed.
End SortPerm.

Lemma sort_terms_perm l : Permutation l (sort_terms l).
Proof.
  unfold sort_terms; rewrite <- msort_perm, map_map; cbn; now rewrite map_id.
Qed.

(** ** Canonical forms are derivable *)

Section Canon.
  Context {S : Sig} {E : list Eqn}.
  Notation D := (Derives S E).

  Lemma cong_map f g l : Forall (fun a => D a (g a)) l ->
    forall xs, D (App f (xs ++ l)) (App f (xs ++ map g l)).
  Proof.
    induction 1 as [|a l Ha _ IH]; intros xs; cbn; [apply d_refl|].
    eapply d_trans; [apply d_cong, Ha|].
    specialize (IH (xs ++ [g a])); now rewrite <- !app_assoc in IH.
  Qed.

  Lemma flatten_derives f : sassoc S f = true ->
    forall l xs, D (App f (xs ++ l)) (App f (xs ++ flatten f l)).
  Proof.
    intros Hf; induction l as [|a l IH]; intros xs; [apply d_refl|].
    assert (Hkeep : D (App f (xs ++ a :: l)) (App f (xs ++ [a] ++ flatten f l))).
    { specialize (IH (xs ++ [a])); now rewrite <- !app_assoc in IH. }
    change (flatten f (a :: l)) with (flat_args f a ++ flatten f l).
    destruct a as [x|g ys]; cbn [flat_args]; [exact Hkeep|].
    destruct (String.eqb_spec g f) as [->|]; cbn [andb]; [|exact Hkeep].
    destruct (Nat.leb_spec 2 (List.length ys)); [|exact Hkeep].
    eapply d_trans; [now apply d_flat|].
    specialize (IH (xs ++ ys)); now rewrite <- !app_assoc in IH.
  Qed.

  Lemma norm_derives f l : D (App f l) (norm S f l).
  Proof.
    unfold norm; set (l' := if sassoc S f then _ else _).
    apply d_trans with (App f l').
    - subst l'; destruct (sassoc S f) eqn:Hf; [|apply d_refl].
      exact (flatten_derives f Hf l []).
    - destruct (scomm S f) eqn:Hc; [|apply d_refl].
      apply d_perm; [exact Hc|apply sort_terms_perm].
  Qed.

  Lemma canon_derives t : D t (canon S t).
  Proof.
    induction t as [x|f l IH] using T_ind'; cbn; [apply d_refl|].
    eapply d_trans; [exact (cong_map f (canon S) l IH [])|apply norm_derives].
  Qed.

  Lemma same_derives a b : same S a b = true -> D a b.
  Proof.
    intros H%T_eqb_eq.
    eapply d_trans; [apply canon_derives|]; rewrite H; apply d_symm, canon_derives.
  Qed.
End Canon.

(** * Positions *)

Fixpoint get_at (t : T) (p : list nat) : option T :=
  match p, t with
  | [], _ => Some t
  | i :: p, App _ l => match nth_error l i with Some a => get_at a p | None => None end
  | _ :: _, Var _ => None
  end.

Fixpoint replace_at (t : T) (p : list nat) (s : T) : T :=
  match p, t with
  | [], _ => s
  | i :: p, App f l =>
      match nth_error l i with
      | Some a => App f (set_nth i (replace_at a p s) l)
      | None => t
      end
  | _ :: _, Var _ => t
  end.

Lemma split_at {A} (l : list A) i a : nth_error l i = Some a ->
  exists xs ys, l = xs ++ a :: ys /\ forall b, set_nth i b l = xs ++ b :: ys.
Proof.
  revert i; induction l as [|x l IH]; intros [|i]; cbn; try discriminate.
  - intros [= ->]; now exists [], l.
  - intros (xs & ys & -> & H)%IH; exists (x :: xs), ys; split; [reflexivity|].
    intros b; cbn; now rewrite H.
Qed.

Lemma replace_derives {S E s s'} : Derives S E s s' ->
  forall p t, get_at t p = Some s -> Derives S E t (replace_at t p s').
Proof.
  intros Hs; induction p as [|i p IH]; intros t; cbn.
  - now intros [= ->].
  - destruct t as [x|f l]; [discriminate|].
    destruct (nth_error l i) as [a|] eqn:Ha; [|discriminate].
    intros H%IH; destruct (split_at l i a Ha) as (xs & ys & Hl & Hset).
    rewrite Hset; rewrite Hl at 1; now apply d_cong.
Qed.

(** * Certificates *)

Record CStep := {
  cs_rule : nat;
  cs_subst : TSubst;
  cs_path : list nat;
  cs_before : list T;
  cs_after : list T;
  cs_conds : list nat;
  (** The term placed at the path, if it differs from the instantiated
      right side by flattening or argument order only. *)
  cs_node : option T
}.

Record CondCert := { cc_lhs : T; cc_rhs : T; cc_steps : list CStep }.

Record Cert := {
  (** Equations taken on trust, such as the results of built-in
      arithmetic.  The soundness theorem is relative to them. *)
  c_trusted : list Eqn;
  c_conds : list CondCert;
  c_start : T;
  c_result : T;
  c_steps : list CStep
}.

Definition Facts := list (T * T).

Fixpoint conds_ok (S : Sig) (facts : Facts) (sb : TSubst) (cs : list (T * T)) (ks : list nat) : bool :=
  match cs, ks with
  | [], [] => true
  | (l, r) :: cs, k :: ks =>
      match nth_error facts k with
      | Some (a, b) => same S a (subst sb l) && same S b (subst sb r)
      | None => false
      end && conds_ok S facts sb cs ks
  | _, _ => false
  end.

Definition redexes (S : Sig) (st : CStep) (l r : T) : option (T * T) :=
  if is_nil (cs_before st) && is_nil (cs_after st) then Some (l, r) else
  match l with
  | App f ls =>
      if sassoc S f && (2 <=? List.length ls)
      then Some (App f (cs_before st ++ ls ++ cs_after st), App f (cs_before st ++ r :: cs_after st))
      else None
  | Var _ => None
  end.

Definition step (S : Sig) (E : list Eqn) (facts : Facts) (cur : T) (st : CStep) : option T :=
  match nth_error E (cs_rule st) with
  | None => None
  | Some e =>
      if conds_ok S facts (cs_subst st) (conds e) (cs_conds st) then
        match redexes S st (subst (cs_subst st) (lhs e)) (subst (cs_subst st) (rhs e)),
              get_at cur (cs_path st) with
        | Some (lt, rt), Some sub =>
            let node := opt_default rt (cs_node st) in
            if same S sub lt && same S node rt then Some (replace_at cur (cs_path st) node) else None
        | _, _ => None
        end
      else None
  end.

Fixpoint run (S : Sig) (E : list Eqn) (facts : Facts) (t : T) (sts : list CStep) : option T :=
  match sts with
  | [] => Some t
  | st :: sts => match step S E facts t st with
                 | Some u => run S E facts u sts
                 | None => None
                 end
  end.

Fixpoint build_facts (S : Sig) (E : list Eqn) (facts : Facts) (cs : list CondCert) : option Facts :=
  match cs with
  | [] => Some facts
  | c :: cs =>
      match run S E facts (cc_lhs c) (cc_steps c) with
      | Some u => if same S u (cc_rhs c)
                  then build_facts S E (facts ++ [(cc_lhs c, cc_rhs c)]) cs else None
      | None => None
      end
  end.

Definition check (S : Sig) (E : list Eqn) (c : Cert) : bool :=
  let E := E ++ c_trusted c in
  match build_facts S E [] (c_conds c) with
  | Some facts =>
      match run S E facts (c_start c) (c_steps c) with
      | Some u => same S u (c_result c)
      | None => false
      end
  | None => false
  end.

(** * Soundness *)

Section Soundness.
  Context {S : Sig} {E : list Eqn}.
  Notation D := (Derives S E).

  Definition facts_ok (facts : Facts) : Prop := forall p, In p facts -> D (fst p) (snd p).

  Lemma conds_ok_sound facts sb : facts_ok facts -> forall cs ks,
    conds_ok S facts sb cs ks = true ->
    forall c, In c cs -> D (subst sb (fst c)) (subst sb (snd c)).
  Proof.
    intros Hf; induction cs as [|[l r] cs IH]; intros [|k ks]; cbn; try discriminate; try easy.
    intros [H1 H2]%andb_true_iff c [<-|Hc]; [|eauto].
    destruct (nth_error facts k) as [[a b]|] eqn:Hk; [|discriminate].
    apply andb_true_iff in H1 as [Ha Hb].
    apply nth_error_In, Hf in Hk; cbn in *.
    eapply d_trans; [apply d_symm, same_derives, Ha|].
    eapply d_trans; [exact Hk|apply same_derives, Hb].
  Qed.

  Lemma redexes_sound st l r lt rt : D l r -> redexes S st l r = Some (lt, rt) -> D lt rt.
  Proof.
    unfold redexes; intros Hlr.
    destruct (_ && _); [now intros [= <- <-]|].
    destruct l as [|f ls]; [discriminate|].
    destruct (sassoc S f) eqn:Hf; cbn [andb]; [|discriminate].
    destruct (Nat.leb_spec 2 (List.length ls)); [|discriminate].
    intros [= <- <-].
    eapply d_trans; [now apply d_symm, d_flat|now apply d_cong].
  Qed.

  Lemma step_sound facts cur st u : facts_ok facts -> step S E facts cur st = Some u -> D cur u.
  Proof.
    unfold step; intros Hf.
    destruct (nth_error E (cs_rule st)) as [e|] eqn:He; [|discriminate].
    destruct (conds_ok _ _ _ _ _) eqn:Hc; [|discriminate].
    destruct (redexes _ _ _ _) as [[lt rt]|] eqn:Hr; [|discriminate].
    destruct (get_at _ _) as [sub|] eqn:Hsub; [|discriminate].
    destruct (_ && _) eqn:Heq; [|discriminate]; intros [= <-].
    apply andb_true_iff in Heq as [H1 H2].
    refine (replace_derives _ _ _ Hsub).
    eapply d_trans; [apply same_derives, H1|].
    eapply d_trans; [|apply d_symm, same_derives, H2].
    refine (redexes_sound _ _ _ _ _ _ Hr).
    apply d_inst; [now apply nth_error_In in He|].
    now apply (conds_ok_sound _ _ Hf _ _ Hc).
  Qed.

  Lemma run_sound facts : facts_ok facts ->
    forall sts t u, run S E facts t sts = Some u -> D t u.
  Proof.
    intros Hf; induction sts as [|st sts IH]; intros t u; cbn.
    - intros [= ->]; apply d_refl.
    - destruct (step S E facts t st) as [v|] eqn:Hv; [|discriminate].
      intros H; eapply d_trans; [eapply step_sound; eauto|eauto].
  Qed.

  Lemma build_facts_sound cs : forall facts res,
    facts_ok facts -> build_facts S E facts cs = Some res -> facts_ok res.
  Proof.
    induction cs as [|c cs IH]; intros facts res Hf; cbn; [now intros [= <-]|].
    destruct (run _ _ _ _ _) as [u|] eqn:Hu; [|discriminate].
    destruct (same S u (cc_rhs c)) eqn:Heq; [|discriminate].
    apply IH; intros p Hp; apply in_app_iff in Hp as [Hp|[<-|[]]]; [auto|]; cbn.
    eapply d_trans; [eapply run_sound; eauto|now apply same_derives].
  Qed.
End Soundness.

(** Every certificate the checker accepts denotes a derivation of
    [start = result] from the equations together with the certificate's
    trusted equations. *)
Theorem check_sound S E c : check S E c = true ->
  Derives S (E ++ c_trusted c) (c_start c) (c_result c).
Proof.
  unfold check.
  destruct (build_facts _ _ _ _) as [facts|] eqn:Hfacts; [|discriminate].
  destruct (run _ _ _ _ _) as [u|] eqn:Hu; [|discriminate].
  intros H; apply (build_facts_sound (S := S)) in Hfacts; [|intros p []].
  eapply d_trans; [eapply run_sound; eauto|now apply same_derives].
Qed.
