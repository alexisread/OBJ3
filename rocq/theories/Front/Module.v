(** Derived data of modules: the subsort closure, the parse dictionary and
    the mixfix forms of operators.  Corresponds to [top/module_*.lsp].

    A module under construction is an ordinary [Module_] value; [refresh]
    recomputes its derived data before each term is parsed. *)

From Stdlib Require Import List String Bool Arith.
From Obj3 Require Import Util Core.Basic Front.Print Front.Parser.
Import ListNotations.
Local Open Scope string_scope.
Local Open Scope list_scope.
Local Open Scope nat_scope.

(** * Subsort closure and connected components *)

Definition Rows := NM.t (NM.t unit).

Definition union (a b : NM.t unit) : NM.t unit := NM.fold (fun k _ m => NM.add k tt m) a b.

(** Reflexive-transitive closure by Warshall's algorithm: [rows] maps each
    sort to the sorts known to be above it. *)
Definition closure (sorts : list SortId) (subs : list (SortId * SortId)) : Rows :=
  let rows0 : Rows := fold_left (fun m s => NM.add s (NM.add s tt (NM.empty _)) m) sorts (NM.empty _) in
  let rows1 := fold_left (fun m '(a, b) =>
    match nm_get a m with
    | Some row => if NM.mem b m then NM.add a (NM.add b tt row) m else m
    | None => m
    end) subs rows0 in
  fold_left (fun m k =>
    match nm_get k m with
    | Some row_k => NM.map (fun row => if NM.mem k row then union row_k row else row) m
    | None => m
    end) sorts rows1.

(** Label every sort with its connected component. *)
Definition components (sorts : list SortId) (subs : list (SortId * SortId)) : NM.t nat :=
  fold_left (fun m '(a, b) =>
    match nm_get a m, nm_get b m with
    | Some x, Some y =>
        if Nat.eqb x y then m else NM.map (fun z => if Nat.eqb z x then y else z) m
    | _, _ => m
    end) subs (fold_left (fun m s => NM.add s s m) sorts (NM.empty _)).

(** * Updates of modules *)

Definition with_derived (m : Module_) le comp by_name dict juxt : Module_ := {|
  m_name := m_name m; m_kind := m_kind m; m_sorts := m_sorts m; m_subs := m_subs m;
  m_le := le; m_comp := comp; m_ops := m_ops m; m_vars := m_vars m; m_rules := m_rules m;
  m_rule_idx := m_rule_idx m; m_ops_by_name := by_name; m_imports := m_imports m;
  m_parse_dict := dict; m_juxt := juxt; m_builtins := m_builtins m; m_principal := m_principal m |}.

Definition with_sorts (m : Module_) sorts subs : Module_ := {|
  m_name := m_name m; m_kind := m_kind m; m_sorts := sorts; m_subs := subs;
  m_le := m_le m; m_comp := m_comp m; m_ops := m_ops m; m_vars := m_vars m; m_rules := m_rules m;
  m_rule_idx := m_rule_idx m; m_ops_by_name := m_ops_by_name m; m_imports := m_imports m;
  m_parse_dict := m_parse_dict m; m_juxt := m_juxt m; m_builtins := m_builtins m;
  m_principal := m_principal m |}.

Definition with_ops (m : Module_) ops : Module_ := {|
  m_name := m_name m; m_kind := m_kind m; m_sorts := m_sorts m; m_subs := m_subs m;
  m_le := m_le m; m_comp := m_comp m; m_ops := ops; m_vars := m_vars m; m_rules := m_rules m;
  m_rule_idx := m_rule_idx m; m_ops_by_name := m_ops_by_name m; m_imports := m_imports m;
  m_parse_dict := m_parse_dict m; m_juxt := m_juxt m; m_builtins := m_builtins m;
  m_principal := m_principal m |}.

Definition with_vars (m : Module_) vars : Module_ := {|
  m_name := m_name m; m_kind := m_kind m; m_sorts := m_sorts m; m_subs := m_subs m;
  m_le := m_le m; m_comp := m_comp m; m_ops := m_ops m; m_vars := vars; m_rules := m_rules m;
  m_rule_idx := m_rule_idx m; m_ops_by_name := m_ops_by_name m; m_imports := m_imports m;
  m_parse_dict := m_parse_dict m; m_juxt := m_juxt m; m_builtins := m_builtins m;
  m_principal := m_principal m |}.

Definition with_rules (m : Module_) rules idx : Module_ := {|
  m_name := m_name m; m_kind := m_kind m; m_sorts := m_sorts m; m_subs := m_subs m;
  m_le := m_le m; m_comp := m_comp m; m_ops := m_ops m; m_vars := m_vars m; m_rules := rules;
  m_rule_idx := idx; m_ops_by_name := m_ops_by_name m; m_imports := m_imports m;
  m_parse_dict := m_parse_dict m; m_juxt := m_juxt m; m_builtins := m_builtins m;
  m_principal := m_principal m |}.

(** Name, imports, built-in sorts and principal sort. *)
Definition with_header (m : Module_) name imports builtins principal : Module_ := {|
  m_name := name; m_kind := m_kind m; m_sorts := m_sorts m; m_subs := m_subs m;
  m_le := m_le m; m_comp := m_comp m; m_ops := m_ops m; m_vars := m_vars m; m_rules := m_rules m;
  m_rule_idx := m_rule_idx m; m_ops_by_name := m_ops_by_name m; m_imports := imports;
  m_parse_dict := m_parse_dict m; m_juxt := m_juxt m; m_builtins := builtins;
  m_principal := principal |}.

Definition with_name (m : Module_) name :=
  with_header m name (m_imports m) (m_builtins m) (m_principal m).
Definition with_imports (m : Module_) imports :=
  with_header m (m_name m) imports (m_builtins m) (m_principal m).
Definition with_builtins (m : Module_) builtins :=
  with_header m (m_name m) (m_imports m) builtins (m_principal m).
Definition with_principal (m : Module_) principal :=
  with_header m (m_name m) (m_imports m) (m_builtins m) principal.

(** * Derived data *)

(** The token an operator is looked up by when parsing. *)
Definition syntactic_key (info : OpInfo) : option string :=
  match syntactic_type info, op_name info with
  | Juxt, _ => None
  | Latefix, _ :: t :: _ => Some t
  | _, t :: _ => Some t
  | _, [] => None
  end.

(** Recompute derived data of a module.  The parse dictionary keeps only
    the most general version of each operator family. *)
Definition refresh (env : Env) (m : Module_) : Module_ :=
  let le := closure (m_sorts m) (m_subs m) in
  let comp := components (m_sorts m) (m_subs m) in
  let by_name := fold_left (fun d o => sm_push (op_key (env_op env o)) o d) (m_ops m) (SM.empty _) in
  let m := with_derived m le comp by_name (SM.empty _) [] in
  let c := mk_ctx env m in
  let aliases := filter (fun o => is_some (op_alias (env_op env o))) (m_ops m) in
  let shown o :=
    let info := env_op env o in
    is_none (op_retract info) &&
    (* no strictly more general overloaded version *)
    forallb (fun o' =>
      Nat.eqb o' o ||
      let i' := env_op env o' in
      negb (c_le c (op_coarity info) (op_coarity i') &&
            le_all c (op_arity info) (op_arity i') &&
            (negb (Nat.eqb (op_coarity info) (op_coarity i')) ||
             negb (nats_eqb (op_arity info) (op_arity i'))))) (overloads c o) &&
    (* not hidden by a view's alias for the same operator *)
    (is_some (op_alias info) ||
     negb (existsb (fun o2 => negb (Nat.eqb o2 o) && same_op c o o2) aliases)) in
  let '(dict, juxt) := fold_left (fun '(dict, juxt) o =>
    if shown o then
      match syntactic_key (env_op env o) with
      | Some k => (sm_push k o dict, juxt)
      | None => (dict, o :: juxt)
      end
    else (dict, juxt)) (m_ops m) (SM.empty _, []) in
  with_derived m le comp by_name dict (rev juxt).

(** * Forms of operators *)

Fixpoint intersperse {A} (sep : A) (l : list A) : list A :=
  match l with
  | [] => []
  | x :: l => match l with [] => [x] | _ => x :: sep :: intersperse sep l end
  end.

(** The form items of a name pattern: each [_] takes the next argument
    sort, with a level given by its entry in [gather]. *)
Fixpoint form_items (prec : nat) (pat : list string) (arity : list SortId) (gather : list string)
    (last : option string) : list FormItem :=
  let token t := match t with Some t => negb (String.eqb t "_") | None => false end in
  match pat with
  | [] => []
  | cur :: pat =>
      if String.eqb cur "_" then
        match arity with
        | s :: arity =>
            let g := hd "" gather in
            let level :=
              if String.eqb g "&" then max_prec
              else if token last && token (hd_error pat) then max_prec
              else if String.eqb g "e" then prec - 1
              else if String.eqb g "E" then prec
              else 0 in
            FArg level s :: form_items prec pat arity (tl gather) (Some cur)
        | [] => form_items prec pat [] gather (Some cur)
        end
      else FTok cur :: form_items prec pat arity gather (Some cur)
  end.

(** Default precedence and argument levels, as
    [mod_eval$$compute_op_form]: precedence, form, prefix syntax. *)
Definition compute_form (name : list string) (arity : list SortId) (assoc : bool)
    (prec_decl : option nat) (gather_decl : option (list string)) : nat * list FormItem * bool :=
  let standard := negb (str_mem "_" name) in
  let last_is_arg := match last_opt name with Some t => String.eqb t "_" | None => false end in
  let first_is_arg := match name with t :: _ => String.eqb t "_" | [] => false end in
  let prefix_unary := last_is_arg && negb (str_mem "_" (removelast name)) in
  let gather :=
    match gather_decl with
    | Some g => g
    | None =>
        if standard then map (fun _ => "&") arity
        else if prefix_unary then ["E"]
        else if assoc then ["e"; "E"]
        else map (fun _ => "E") arity
    end in
  let prec :=
    match prec_decl with
    | Some p => p
    | None =>
        if standard then 0
        else if negb first_is_arg && negb last_is_arg then 0
        else if prefix_unary then 15
        else 41
    end in
  let pat :=
    if standard then
      match arity with
      | [] => name
      | _ => name ++ ["("] ++ intersperse "," (map (fun _ => "_") arity) ++ [")"]
      end
    else name in
  (prec, form_items prec pat arity gather None, standard).
