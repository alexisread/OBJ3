(** Matching modulo associativity and commutativity, on flattened terms.
    Counterpart of [lean/Obj3/Core/Match.lean], and it tries the matches in
    the same order:

    - syntactic and commutative matching by decomposition;
    - associative matching as sequence matching, where a variable takes a
      non-empty contiguous block of arguments;
    - AC matching as multiset matching: non-variable patterns first (each
      takes one subject argument), then variables already bound, then a
      distribution of the remaining arguments over the free variables.

    Identity is handled the OBJ3 way, by identity completion of rules, and
    idempotence by the rule [x op x = x], so neither appears here.

    Unlike the Lean version, which is [partial], every function here is
    structurally recursive: matching is total and needs no fuel.  The
    matcher is written in continuation-passing style over an abstract type
    of answers [R], so the rewriter can try matches one at a time and stop
    at the first one whose condition holds. *)

From Stdlib Require Import List String Bool Arith.
From Obj3 Require Import Util Core.Basic.
Import ListNotations.
Local Open Scope string_scope.
Local Open Scope list_scope.
Local Open Scope nat_scope.

(** Equality modulo associativity and commutativity (both terms are
    flattened, so only the order of arguments of commutative operators can
    differ). *)
Fixpoint eqAC (c : Ctx) (a b : Term) {struct a} : bool :=
  phys_eq a b ||
  match a, b with
  | TApp o l _ _, TApp o' l' _ _ =>
      same_op c o o' && Nat.eqb (List.length l) (List.length l') &&
      if op_comm (c_op c o) then
        (* multiset equality *)
        (fix multi (l rest : list Term) : bool :=
           match l with
           | [] => true
           | x :: l => match remove_first (eqAC c x) rest with
                       | Some rest' => multi l rest'
                       | None => false
                       end
           end) l l'
      else all2 (eqAC c) l l'
  | _, _ => eqv a b
  end.

Lemma eqAC_refl c t : eqAC c t t = true.
Proof.
  induction t as [x s|o l s nf IH|l s] using term_ind'; cbn [eqAC].
  - exact (eqv_refl (TVar x s)).
  - unfold same_op; rewrite !Nat.eqb_refl; cbn.
    destruct (op_comm _).
    + induction IH as [|a l Ha _ IHl]; cbn; [reflexivity|now rewrite Ha].
    + induction IH as [|a l Ha _ IHl]; cbn; [reflexivity|now rewrite Ha].
  - exact (eqv_refl (TLit l s)).
Qed.

(** Remove one occurrence of each of [xs] from [l] (multiset difference);
    [None] if some element is missing. *)
Fixpoint mset_remove (c : Ctx) (l xs : list Term) : option (list Term) :=
  match xs with
  | [] => Some l
  | x :: xs => match remove_first (fun a => eqAC c a x) l with
               | Some l' => mset_remove c l' xs
               | None => None
               end
  end.

(** The arguments an AC extension leaves over are passed on as the binding
    of this variable. *)
Definition rest_var : string := "%rest".

Section Match.
  Context {R : Type}.
  Variable fail : R.
  (** Try the first; on failure, the second. *)
  Variable alt : R -> (unit -> R) -> R.
  Variable c : Ctx.

  (** ** AC: distributing arguments over variables *)

  (** Choose [need] elements out of [ss] (of length [len]); [chosen] and
      [left] collect the ones taken and passed over, in reverse. *)
  Fixpoint combos (need len : nat) (ss chosen left : list Term)
      (k : list Term -> list Term -> R) : R :=
    match need with
    | 0 => k (rev chosen) (rev_append left ss)
    | S need' =>
        match ss with
        | [] => fail
        | s :: ss' =>
            if len <? need then fail else
            alt (combos need' (len - 1) ss' (s :: chosen) left k)
                (fun _ => combos need (len - 1) ss' chosen (s :: left) k)
        end
    end.

  (** Try the elements of a list in turn. *)
  Fixpoint first_of {A} (l : list A) (f : A -> R) : R :=
    match l with
    | [] => fail
    | x :: l => alt (f x) (fun _ => first_of l f)
    end.

  (** Distribute [ss] over the variables [xs]: each gets a non-empty
      sub-multiset whose sum has a sort below the variable's sort, smallest
      first.  With [ext] some arguments must be left over. *)
  Fixpoint distribute (f : OpId) (xs : list (string * SortId)) (ss : list Term)
      (sb : Subst) (ext : bool) (k : Subst -> R) {struct xs} : R :=
    match xs with
    | [] =>
        if is_nil ss then k sb
        else if ext then k ((rest_var, mk_group c f ss) :: sb)
        else fail
    | (x, srt) :: xs' =>
        match slookup sb x with
        | Some t =>
            (* bound earlier in this distribution (repeated variable) *)
            match mset_remove c ss (assoc_args c f t) with
            | Some ss' => distribute f xs' ss' sb ext k
            | None => fail
            end
        | None =>
            let n := List.length ss in
            if is_nil xs' && negb ext then
              if is_nil ss then fail else
              let t := mk_group c f ss in
              if c_le c (term_sort t) srt then k ((x, t) :: sb) else fail
            else if negb (is_nil xs') && (n <? List.length (dedup String.eqb (map fst xs)))
            then fail
            else
              (* x takes a non-empty subset, leaving enough for the others *)
              let need := List.length (filter
                (fun y => negb (String.eqb y x) && is_none (slookup sb y))
                (dedup String.eqb (map fst xs'))) in
              let max_take := if ext then n - need - 1 else n - need in
              first_of (seq 1 max_take) (fun size =>
                combos size n ss [] [] (fun chosen others =>
                  let t := mk_group c f chosen in
                  if c_le c (term_sort t) srt
                  then distribute f xs' others ((x, t) :: sb) ext k
                  else fail))
        end
    end.

  (** Variables bound before the distribution started come first. *)
  Fixpoint remove_bound (f : OpId) (bound : list Term) (ss : list Term) : option (list Term) :=
    match bound with
    | [] => Some ss
    | t :: bound => match mset_remove c ss (assoc_args c f t) with
                    | Some ss' => remove_bound f bound ss'
                    | None => None
                    end
    end.

  Definition match_ac_vars (f : OpId) (xs : list (string * SortId)) (ss : list Term)
      (sb : Subst) (ext : bool) (k : Subst -> R) : R :=
    match remove_bound f (filter_map (fun '(x, _) => slookup sb x) xs) ss with
    | Some ss' => distribute f (filter (fun '(x, _) => is_none (slookup sb x)) xs) ss' sb ext k
    | None => fail
    end.

  Definition var_of (p : Term) : option (string * SortId) :=
    match p with TVar x s => Some (x, s) | _ => None end.

  (** ** Argument lists, given the matcher for single arguments *)

  Section Args.
    Variable mk : Term -> Term -> Subst -> (Subst -> R) -> R.

    Fixpoint match_list (ps ss : list Term) (sb : Subst) (k : Subst -> R) {struct ps} : R :=
      match ps, ss with
      | [], [] => k sb
      | p :: ps', s :: ss' => mk p s sb (fun sb' => match_list ps' ss' sb' k)
      | _, _ => fail
      end.

    (** Associative (sequence) matching of flattened argument lists. *)
    Fixpoint match_seq (f : OpId) (ps ss : list Term) (sb : Subst) (k : Subst -> R)
        {struct ps} : R :=
      match ps with
      | [] => if is_nil ss then k sb else fail
      | p :: ps' =>
          if List.length ss <? List.length ps then fail else
          match p with
          | TVar x srt =>
              match slookup sb x with
              | Some t =>
                  let elems := assoc_args c f t in
                  let n := List.length elems in
                  if (n <=? List.length ss) && all2 (eqAC c) ss elems
                  then match_seq f ps' (skipn n ss) sb k
                  else fail
              | None =>
                  first_of (seq 1 (List.length ss - List.length ps')) (fun len =>
                    let t := mk_group c f (firstn len ss) in
                    if c_le c (term_sort t) srt
                    then match_seq f ps' (skipn len ss) ((x, t) :: sb) k
                    else fail)
              end
          | _ =>
              match ss with
              | s :: ss' => mk p s sb (fun sb' => match_seq f ps' ss' sb' k)
              | [] => fail
              end
          end
      end.

    (** One argument of [ss] for a pattern: [try s others] for each element,
        skipping repeated ones.  [before] and [tried] are in reverse. *)
    Fixpoint each_arg (ss before tried : list Term) (try_ : Term -> list Term -> R) : R :=
      match ss with
      | [] => fail
      | s :: ss' =>
          if existsb (eqv s) tried then each_arg ss' (s :: before) tried try_
          else alt (try_ s (rev_append before ss'))
                   (fun _ => each_arg ss' (s :: before) (s :: tried) try_)
      end.

    (** The non-variable patterns of an AC match, then [k] on what is left. *)
    Fixpoint match_ac_nonvars (ps ss : list Term) (sb : Subst)
        (k : list Term -> Subst -> R) {struct ps} : R :=
      match ps with
      | [] => k ss sb
      | p :: ps' =>
          if is_var p then match_ac_nonvars ps' ss sb k
          else each_arg ss [] [] (fun s others =>
                 mk p s sb (fun sb' => match_ac_nonvars ps' others sb' k))
      end.

    (** AC (multiset) matching.  With [ext] the match must leave some
        subject arguments, which are bound to [rest_var]. *)
    Definition match_ac (f : OpId) (ps ss : list Term) (sb : Subst) (ext : bool)
        (k : Subst -> R) : R :=
      let xs := filter_map var_of ps in
      match_ac_nonvars ps ss sb (fun ss' sb' => match_ac_vars f xs ss' sb' ext k).
  End Args.

  (** Match pattern [p] against subject [s], extending [sb], and call [k]
      on each resulting substitution until one succeeds. *)
  Fixpoint match_k (p s : Term) (sb : Subst) (k : Subst -> R) {struct p} : R :=
    match p with
    | TVar x srt =>
        match slookup sb x with
        | Some t => if eqAC c t s then k sb else fail
        | None => if c_le c (term_sort s) srt then k ((x, s) :: sb) else fail
        end
    | TLit l _ =>
        match s with
        | TLit l' _ => if lit_eqb l l' then k sb else fail
        | _ => fail
        end
    | TApp f ps _ _ =>
        match s with
        | TApp g ss _ _ =>
            if negb (same_op c f g) then fail else
            let info := c_op c f in
            if op_assoc info then
              if op_comm info then match_ac match_k f ps ss sb false k
              else match_seq match_k f ps ss sb k
            else
              match op_comm info && Nat.eqb (List.length ps) 2, ss with
              | true, [a; b] =>
                  alt (match_list match_k ps [a; b] sb k)
                      (fun _ => match_list match_k ps [b; a] sb k)
              | _, _ => match_list match_k ps ss sb k
              end
        | _ => fail
        end
    end.
End Match.

(** First match, as a plain function. *)
Definition first_match (c : Ctx) (p s : Term) : option Subst :=
  match_k None (fun a b => match a with Some _ => a | None => b tt end) c p s [] Some.
