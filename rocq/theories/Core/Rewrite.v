(** The rewrite engine: order-sorted conditional rewriting with operator
    evaluation strategies.  Counterpart of [lean/Obj3/Core/Rewrite.lean].

    - [run] follows the operator's strategy (default: all arguments left to
      right, then the top); a [0] tries the rules at the top, and a
      successful rewrite renormalizes the result.
    - Rules of associative operators are applied with A or AC "extensions":
      the left side may match part of a flattened argument list.
    - Already-normal subterms carry a flag, so renormalizing the right side
      of a rule does not revisit the bindings of its variables.
    - Optionally every step is recorded, so that the certificate checker in
      [Cert/] can re-validate it.

    Rewriting need not terminate, so [run] takes fuel; the command line
    program supplies the largest OCaml integer.  Everything else, matching
    included, is total outright. *)

From Stdlib Require Import List String Bool Arith NArith.
From Obj3 Require Import Util Core.Basic Core.Match.
Import ListNotations.
Local Open Scope string_scope.
Local Open Scope list_scope.
Local Open Scope nat_scope.

(** One recorded rewrite step: [st_redex] was replaced by [st_contractum]
    using rule number [st_rule] of the module (or a built-in), with matching
    substitution [st_subst]. *)
Record Step := {
  st_rule : nat;
  st_subst : Subst;
  st_redex : Term;
  st_contractum : Term;
  (** arguments of an associative operator left untouched by an A/AC
      extension: both for A, [st_before] only for AC *)
  st_before : list Term;
  st_after : list Term;
  st_builtin : bool;
  (** the stored value of a [memo] constant (derivation not repeated) *)
  st_memo : bool;
  (** indices into [rs_conds] of the condition evaluations that justified
      this step *)
  st_conds : list nat;
  (** argument positions from the root of the term being normalized down to
      the rewritten node, and the term that replaced the node (the
      contractum, or for an extension the whole new node) *)
  st_path : list nat;
  st_node : Term
}.

(** A recorded evaluation of a rule condition to a true value. *)
Record CondRec := { cr_start : Term; cr_steps : list Step; cr_result : Term }.

Record RState := {
  rs_rewrites : N;
  rs_record : bool;
  rs_overflow : bool;            (* recording was cut off *)
  rs_steps : list Step;          (* latest first *)
  rs_nsteps : N;                 (* including those of enclosing terms *)
  rs_conds : list CondRec;       (* latest first *)
  rs_nconds : nat;
  rs_pending : list nat;         (* conditions of the step under way *)
  rs_path : list nat;            (* current position, innermost first *)
  rs_memo : NM.t Term            (* normal forms of [memo] constants *)
}.

Definition init_state (record : bool) (memo : NM.t Term) : RState := {|
  rs_rewrites := 0; rs_record := record; rs_overflow := false; rs_steps := [];
  rs_nsteps := 0; rs_conds := []; rs_nconds := 0; rs_pending := []; rs_path := [];
  rs_memo := memo |}.

Definition rewrite_limit : N := 5000000.
(** Stop recording (but keep rewriting) after this many steps. *)
Definition record_max : N := 20000.

(** Results carry the state even on errors, to report the rewrite count. *)
Inductive Res (A : Type) :=
| ROk (a : A) (s : RState)
| RErr (e : string) (s : RState).
Arguments ROk {A}. Arguments RErr {A}.

Definition RM (A : Type) := RState -> Res A.
Definition rret {A} (a : A) : RM A := fun s => ROk a s.
Definition rbind {A B} (m : RM A) (f : A -> RM B) : RM B :=
  fun s => match m s with ROk a s' => f a s' | RErr e s' => RErr e s' end.
Definition rmod (f : RState -> RState) : RM unit := fun s => ROk tt (f s).

Declare Scope rm_scope.
Delimit Scope rm_scope with rm.
Notation "'let*' x := m 'in' k" := (rbind m (fun x => k))
  (at level 200, x pattern, right associativity) : rm_scope.
Notation "m ;; k" := (rbind m (fun _ => k)) (at level 100, right associativity) : rm_scope.
Local Open Scope rm_scope.

(** Record updates. *)
Definition set_path (p : list nat) (s : RState) : RState := {|
  rs_rewrites := rs_rewrites s; rs_record := rs_record s; rs_overflow := rs_overflow s;
  rs_steps := rs_steps s; rs_nsteps := rs_nsteps s; rs_conds := rs_conds s;
  rs_nconds := rs_nconds s; rs_pending := rs_pending s; rs_path := p; rs_memo := rs_memo s |}.
Definition set_steps (l : list Step) (n : N) (s : RState) : RState := {|
  rs_rewrites := rs_rewrites s; rs_record := rs_record s; rs_overflow := rs_overflow s;
  rs_steps := l; rs_nsteps := n; rs_conds := rs_conds s;
  rs_nconds := rs_nconds s; rs_pending := rs_pending s; rs_path := rs_path s; rs_memo := rs_memo s |}.
Definition set_pending (l : list nat) (s : RState) : RState := {|
  rs_rewrites := rs_rewrites s; rs_record := rs_record s; rs_overflow := rs_overflow s;
  rs_steps := rs_steps s; rs_nsteps := rs_nsteps s; rs_conds := rs_conds s;
  rs_nconds := rs_nconds s; rs_pending := l; rs_path := rs_path s; rs_memo := rs_memo s |}.
Definition set_record (b : bool) (s : RState) : RState := {|
  rs_rewrites := rs_rewrites s; rs_record := b; rs_overflow := rs_overflow s;
  rs_steps := rs_steps s; rs_nsteps := rs_nsteps s; rs_conds := rs_conds s;
  rs_nconds := rs_nconds s; rs_pending := rs_pending s; rs_path := rs_path s; rs_memo := rs_memo s |}.
Definition add_memo (o : OpId) (v : Term) (s : RState) : RState := {|
  rs_rewrites := rs_rewrites s; rs_record := rs_record s; rs_overflow := rs_overflow s;
  rs_steps := rs_steps s; rs_nsteps := rs_nsteps s; rs_conds := rs_conds s;
  rs_nconds := rs_nconds s; rs_pending := rs_pending s; rs_path := rs_path s;
  rs_memo := NM.add o v (rs_memo s) |}.
Definition add_cond (r : CondRec) (s : RState) : RState := {|
  rs_rewrites := rs_rewrites s; rs_record := rs_record s; rs_overflow := rs_overflow s;
  rs_steps := rs_steps s; rs_nsteps := rs_nsteps s; rs_conds := r :: rs_conds s;
  rs_nconds := S (rs_nconds s); rs_pending := [rs_nconds s]; rs_path := rs_path s;
  rs_memo := rs_memo s |}.

(** What the normalizer is doing: evaluating a term, following the rest of
    a strategy on it, or handing back a normal form. *)
Inductive Mode :=
| Eval (t : Term)
| Reduce (t : Term) (strat : list nat)
| Ret (t : Term).

(** What to do with a normal form once it is found. *)
Inductive Frame :=
(** put it back as argument [k], then follow the rest of the strategy *)
| KArg (t : Term) (k : nat) (rest : list nat)
(** argument [j] of an associative operator (it was [a]), with those still
    to do and those already done, latest first *)
| KAssoc (t : Term) (j : nat) (a : Term) (todo rdone : list Term) (changed : bool)
(** store it as the value of a [memo] constant *)
| KMemo (o : OpId) (t : Term) (record : bool) (pending path : list nat).

(** Native built-in rules ([bq]): the function receives the bindings of the
    left side's variables, in order of occurrence. *)
Definition BuiltinFn := Ctx -> list Term -> option Term.

Definition is_true (c : Ctx) (t : Term) : bool :=
  match t with
  | TApp o [] _ _ =>
      strs_eqb (op_name (c_op c o)) ["true"] && String.eqb (op_module (c_op c o)) "TRUTH-VALUE"
  | _ => false
  end.

Definition default_strat (n : nat) : list nat := seq 1 n ++ [0].

(** The rules for an operator: those whose left side has a version of it at
    the head, with their numbers in the module. *)
Definition rules_for (c : Ctx) (o : OpId) : list (nat * Rule) :=
  match nm_get o (c_rules_of c) with
  | Some rs => rs
  | None =>
      filter (fun '(_, r) => match r_lhs r with
                             | TApp o' _ _ _ => same_op c o o'
                             | _ => false
                             end)
        (opt_default [] (sm_get (op_key (c_op c o)) (m_rule_idx (c_mod c))))
  end.

Definition violates_idcond (c : Ctx) (r : Rule) (sb : Subst) : bool :=
  existsb (forallb (fun '(x, v) => match slookup sb x with
                                   | Some t => eqAC c t v
                                   | None => false
                                   end)) (r_idcond r).

Section Engine.
  Variable c : Ctx.
  Variable builtins : string -> option BuiltinFn.

  (** Keep track of the position while recording. *)
  Definition enter (k : nat) (s : RState) : RState :=
    if rs_record s then set_path (k :: rs_path s) s else s.
  Definition leave (s : RState) : RState :=
    if rs_record s then set_path (tl (rs_path s)) s else s.

  (** Count a rewrite and, when recording, add the step that [mk] makes
      from the pending conditions and the current path. *)
  Definition count_step (mk : list nat -> list nat -> Step) : RM unit := fun s =>
    if (rewrite_limit <=? rs_rewrites s)%N then RErr "rewrite limit exceeded" s else
    let full := rs_record s && (record_max <=? rs_nsteps s)%N in
    let record := rs_record s && negb full in
    ROk tt {|
      rs_rewrites := (rs_rewrites s + 1)%N;
      rs_record := record;
      rs_overflow := rs_overflow s || full;
      rs_steps := if record then mk (rs_pending s) (rev (rs_path s)) :: rs_steps s else rs_steps s;
      rs_nsteps := if record then (rs_nsteps s + 1)%N else rs_nsteps s;
      rs_conds := rs_conds s; rs_nconds := rs_nconds s;
      rs_pending := []; rs_path := rs_path s; rs_memo := rs_memo s |}.

  (** A step made without a rule of the module. *)
  Definition native_step (redex contractum : Term) (memo : bool) (conds path : list nat) : Step := {|
    st_rule := 0; st_subst := []; st_redex := redex; st_contractum := contractum;
    st_before := []; st_after := []; st_builtin := true; st_memo := memo;
    st_conds := conds; st_path := path; st_node := contractum |}.

  Definition memo_step (t r : Term) : RM unit :=
    if eqv r t then rret tt else count_step (native_step t r true).

  (** Instantiate the right side, or run the built-in. *)
  Definition inst_rhs (r : Rule) (sb : Subst) : option Term :=
    match r_rhs r with
    | RTerm rhs => Some (subst_apply c sb rhs)
    | RBuiltin nm =>
        match builtins nm with
        | Some f => f c (map (fun '(x, _) => opt_default (TVar x 0) (slookup sb x))
                             (term_vars (r_lhs r)))
        | None => None
        end
    end.

  (** Matching with rules attached to the matches: answers are actions, and
      an action without a result means "try the next match". *)
  Definition no_match {A} : RM (option A) := rret None.
  Definition alt_match {A} (m : RM (option A)) (m' : unit -> RM (option A)) : RM (option A) :=
    fun s => match m s with
             | ROk None s' => m' tt s'
             | r => r
             end.

  Section Rules.
    (** Normalization, for the conditions of rules. *)
    Variable normalize : Term -> RM Term.

    (** Check the condition of [r] under [sb] and build the contractum. *)
    Definition fire (r : Rule) (sb : Subst) : RM (option Term) :=
      if violates_idcond c r sb then rret None else
      rmod (set_pending []) ;;
      match r_cond r with
      | None => rret (inst_rhs r sb)
      | Some cnd => fun s =>
          let start := subst_apply c sb cnd in
          (* the condition's steps are kept apart from the main list, unless
             recording or the reduction was cut off *)
          let rejoin s' := set_steps (rs_steps s' ++ rs_steps s) (rs_nsteps s') s' in
          match normalize start (set_path [] (set_steps [] (rs_nsteps s) s)) with
          | RErr e s' => RErr e (rejoin s')
          | ROk cv s' =>
              let s' := set_path (rs_path s) s' in
              let res := if is_true c cv then inst_rhs r sb else None in
              if rs_record s' then
                let sub := rs_steps s' in
                let s' := set_pending [] (set_steps (rs_steps s) (rs_nsteps s) s') in
                ROk res (if is_some res
                         then add_cond {| cr_start := start; cr_steps := rev' sub; cr_result := cv |} s'
                         else s')
              else ROk res (rejoin s')
          end
      end.

    (** Fire on a match and keep the substitution with the result. *)
    Definition fire_with (r : Rule) (sb : Subst) : RM (option (Subst * Term)) :=
      let* res := fire r sb in
      rret (option_map (fun t => (sb, t)) res).

    Definition not_rest (p : string * Term) : bool := negb (String.eqb (fst p) rest_var).

    (** Try rule number [ri] at the top of [t]. *)
    Definition apply_rule (ri : nat) (r : Rule) (t : Term) : RM (option Term) :=
      let step sb redex contractum before after node conds path := {|
        st_rule := ri; st_subst := sb; st_redex := redex; st_contractum := contractum;
        st_before := before; st_after := after; st_builtin := is_builtin r; st_memo := false;
        st_conds := conds; st_path := path; st_node := node |} in
      (* the rule itself *)
      let* res := match_k no_match alt_match c (r_lhs r) t [] (fire_with r) in
      match res with
      | Some (sb, t') => count_step (step sb t t' [] [] t') ;; rret (Some t')
      | None =>
      (* extensions for associative operators *)
      match t, r_lhs r with
      | TApp f ss _ _, TApp _ ps _ _ =>
          let info := c_op c f in
          if negb (op_assoc info) then rret None else
          if op_comm info then
            let* res := match_ac no_match alt_match c (match_k no_match alt_match c)
                f ps ss [] true (fun sb =>
                  match slookup sb rest_var with
                  | None => rret None
                  | Some rest =>
                      let* res := fire_with r (filter not_rest sb) in
                      rret (option_map (fun '(sb, t') => (sb, t', rest)) res)
                  end) in
            match res with
            | Some (sb, t', rest) =>
                let result := mk_app c f [t'; rest] in
                count_step (fun conds path =>
                  let rest_args := assoc_args c f rest in
                  let redex := mk_group c f (opt_default ss (mset_remove c ss rest_args)) in
                  step sb redex t' rest_args [] result conds path) ;;
                rret (Some result)
            | None => rret None
            end
          else
            (* A extensions: match a proper contiguous window *)
            let n := List.length ss in
            let m := List.length ps in
            first_of no_match alt_match (seq m (n - m)) (fun len =>
              first_of no_match alt_match (seq 0 (n - len + 1)) (fun i =>
                let window := firstn len (skipn i ss) in
                let* res := match_seq no_match alt_match c (match_k no_match alt_match c)
                              f ps window [] (fire_with r) in
                match res with
                | Some (sb, t') =>
                    let before := firstn i ss in
                    let after := skipn (i + len) ss in
                    let result := mk_app c f (before ++ t' :: after) in
                    count_step (fun conds path =>
                      step sb (mk_group c f window) t' before after result conds path) ;;
                    rret (Some result)
                | None => rret None
                end))
      | _, _ => rret None
      end
      end.

    (** Try the module's rules at the top of [t]; the first rule that
        applies gives the result. *)
    Definition apply_rules (t : Term) : RM (option Term) :=
      match t with
      | TApp o l _ _ =>
          match op_retract (c_op c o) with
          | Some (_, to) =>
              (* retracts r:A>B(t) disappear once t has sort B *)
              let a := nth 0 l term_dflt in
              if c_le c (term_sort a) to
              then count_step (native_step t a false) ;; rret (Some a)
              else rret None
          | None =>
              first_of no_match alt_match (rules_for c o) (fun '(ri, r) => apply_rule ri r t)
          end
      | _ => rret None
      end.
  End Rules.

  (** The normalizer as a loop with an explicit stack: every call of [run]
      is a tail call except those for conditions of rules. *)
  Fixpoint run (fuel : nat) (m : Mode) (stk : list Frame) (s : RState) {struct fuel} : Res Term :=
    match fuel with
    | 0 => RErr "out of fuel" s
    | S fuel =>
      match m with
      | Eval (TApp o l _ nf as t) =>
          if nf then run fuel (Ret t) stk s else
          let info := c_op c o in
          let strat := match op_strat info with
                       | Some st => st
                       | None => default_strat (List.length l)
                       end in
          if op_memo info && is_nil l then
            match nm_get o (rs_memo s) with
            | Some r =>
                match memo_step t r s with
                | ROk _ s => run fuel (Ret r) stk s
                | RErr e s => RErr e s
                end
            | None =>
                run fuel (Reduce t strat)
                  (KMemo o t (rs_record s) (rs_pending s) (rs_path s) :: stk) (set_record false s)
            end
          else run fuel (Reduce t strat) stk s
      | Eval t => run fuel (Ret t) stk s
      | Reduce (TApp o l _ _ as t) (i :: rest) =>
          match i with
          | 0 =>
              match apply_rules (fun t => run fuel (Eval t) []) t s with
              | ROk (Some t') s => run fuel (Eval t') stk s
              | ROk None s => run fuel (Reduce t rest) stk s
              | RErr e s => RErr e s
              end
          | S k =>
              if op_assoc (c_op c o) then
                (* reduce all arguments, then the top only (as rew$!reduce does) *)
                match l with
                | a :: todo => run fuel (Eval a) (KAssoc t 0 a todo [] false :: stk) (enter 0 s)
                | [] => run fuel (Reduce t [0]) stk s
                end
              else
                match nth_error l k with
                | Some a =>
                    if is_nf a then run fuel (Reduce t rest) stk s
                    else run fuel (Eval a) (KArg t k rest :: stk) (enter k s)
                | None => run fuel (Reduce t rest) stk s
                end
          end
      | Reduce t _ => run fuel (Ret (mark_nf t)) stk s
      | Ret v =>
          match stk with
          | [] => ROk v s
          | KArg t k rest :: stk =>
              let s := leave s in
              match t with
              | TApp o l srt nf =>
                  let l' := set_nth k v l in
                  let t' := if eqv v (nth k l term_dflt) then TApp o l' srt nf else mk_app c o l' in
                  match t' with
                  | TApp o' _ _ _ =>
                      if same_op c o o' then run fuel (Reduce t' rest) stk s
                      else run fuel (Eval t') stk s
                  | _ => run fuel (Eval t') stk s
                  end
              | _ => run fuel (Ret t) stk s
              end
          | KAssoc t j a todo rdone changed :: stk =>
              let s := leave s in
              let changed := changed || (negb (is_nf a) && (negb (is_nf v) || negb (eqv v a))) in
              let rdone := v :: rdone in
              match todo with
              | next :: todo =>
                  run fuel (Eval next) (KAssoc t (S j) next todo rdone changed :: stk) (enter (S j) s)
              | [] =>
                  match t with
                  | TApp o _ srt nf =>
                      let l := rev rdone in
                      let t' := if changed then mk_app c o l else TApp o l srt nf in
                      match t' with
                      | TApp o' _ _ _ =>
                          if same_op c o o' then run fuel (Reduce t' [0]) stk s
                          else run fuel (Eval t') stk s
                      | _ => run fuel (Eval t') stk s
                      end
                  | _ => run fuel (Ret t) stk s
                  end
              end
          | KMemo o t record pending path :: stk =>
              let s := add_memo o v (set_path path (set_pending pending (set_record record s))) in
              match memo_step t v s with
              | ROk _ s => run fuel (Ret v) stk s
              | RErr e s => RErr e s
              end
          end
      end
    end.
End Engine.

(** Work out operator families and rule lists for the module's operators.
    Operators outside the module (retracts) keep the slow path. *)
Definition prepare (c : Ctx) : Ctx :=
  let ops := m_ops (c_mod c) in
  let fam := fold_left (fun fam o =>
      let os := overloads c o in
      if nat_mem o os then NM.add o os fam else fam) ops (NM.empty _) in
  let c := {| c_env := c_env c; c_mod := c_mod c; c_fam := fam; c_rules_of := NM.empty _ |} in
  {| c_env := c_env c; c_mod := c_mod c; c_fam := fam;
     c_rules_of := fold_left (fun m o => NM.add o (rules_for c o) m) ops (NM.empty _) |}.

(** Reduce a term in a module context. *)
Definition reduce_term (c : Ctx) (builtins : string -> option BuiltinFn) (fuel : nat)
    (t : Term) (record : bool) (memo : NM.t Term) : Res Term :=
  run (prepare c) builtins fuel (Eval t) [] (init_state record memo).
