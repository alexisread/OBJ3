(** Module bodies, module expressions (including instantiation of
    parameterized modules), views, and the commands.

    Parameterized modules are kept as templates (their tokens) and
    re-elaborated for each instance, with the parameter's sorts and
    operators bound by the view.  This replaces the Lisp code's
    copy-and-rename machinery in [modexp/] for the cases the examples
    use. *)

From Stdlib Require Import List String Ascii Bool Arith NArith ZArith.
From Obj3 Require Import Util Core.Basic Core.Match Core.Rewrite.
From Obj3 Require Import Front.Lexer Front.Print Front.Parser Front.Module Front.Top.
From Obj3 Require Import Cert.Export.
From Obj3 Require Cert.Logic.
Import ListNotations.
Local Open Scope string_scope.
Local Open Scope list_scope.
Local Open Scope nat_scope.
Local Open Scope top_scope.

(** * Views *)

(** The image of a theory operator: parameter variables and a term. *)
Definition OpImage := (list string * Term)%type.
(** Theory sort names to sorts, and theory operator keys to images. *)
Definition SortMap := list (string * SortId).
Definition OpMap := list (string * OpImage).

(** Does a name belong to the theory or one of the theories it is built
    from (and not to a protected object such as BOOL)? *)
Definition in_theory (env : Env) (th : Module_) (module : string) : bool :=
  String.eqb module (m_name th) ||
  match sm_get module (e_modules env) with
  | Some m => String.eqb (m_kind m) "th"
  | None => false
  end.

Definition theory_sorts (env : Env) (th : Module_) : list SortId :=
  filter (fun s => in_theory env th (so_module (env_sort env s))) (m_sorts th).
Definition theory_ops (env : Env) (th : Module_) : list OpId :=
  filter (fun o => is_none (op_retract (env_op env o)) &&
                   in_theory env th (op_module (env_op env o))) (m_ops th).

(** The image of a sort under a map on names. *)
Definition map_sort (env : Env) (sm : SortMap) (s : SortId) : SortId :=
  opt_default s (assoc_str (so_name (env_sort env s)) sm).

(** The operator applied to one variable per argument. *)
Definition op_image (o : OpId) (arity : list SortId) (coarity : SortId) : OpImage :=
  let vs := map (fun i => "%v" ++ show_nat i)%string (seq 0 (List.length arity)) in
  (vs, TApp o (map (fun '(v, s) => TVar v s) (combine vs arity)) coarity false).

Definition has_key {A} (k : string) (l : list (string * A)) : bool := is_some (assoc_str k l).

(** Default images for theory operators that a view does not mention: the
    operator of the same name if there is one, else one with the right
    rank. *)
Definition default_ops (env : Env) (th target : Module_) (sm : SortMap) (om : OpMap) : OpMap :=
  fold_left (fun om o =>
    let info := env_op env o in
    let key := op_key info in
    let named o2 := String.eqb (op_key (env_op env o2)) key in
    if has_key key om then om else
    match filter_map (fun o2 => if named o2 then op_alias (env_op env o2) else None) (m_ops target) with
    | image :: _ => (key, image) :: om
    | [] =>
        if existsb (fun o2 => named o2 && Nat.eqb (List.length (op_arity (env_op env o2)))
                                                  (List.length (op_arity info))) (m_ops target)
        then om else
        let ar := map (map_sort env sm) (op_arity info) in
        let co := map_sort env sm (op_coarity info) in
        let cands := filter (fun o2 =>
          let i2 := env_op env o2 in
          is_none (op_alias i2) && is_none (op_retract i2) &&
          nats_eqb (op_arity i2) ar && Nat.eqb (op_coarity i2) co) (m_ops target) in
        let own := filter (fun o2 => String.eqb (op_module (env_op env o2)) (m_name target)) cands in
        match own ++ cands with
        | o2 :: _ => (key, op_image o2 ar co) :: om
        | [] => om
        end
    end) (theory_ops env th) om.

(** Sorts go to the sort of the same name or to the principal sort. *)
Definition default_sorts (env : Env) (th target : Module_) : SortMap :=
  let fallback := opt_default (opt_default 0 (last_opt (m_sorts target))) (m_principal target) in
  rev (map (fun s =>
    let n := so_name (env_sort env s) in
    (n, opt_default fallback
          (find (fun t => String.eqb (so_name (env_sort env t)) n) (m_sorts target))))
    (theory_sorts env th)).

(** An actual module with the sort and operator maps of a view onto it. *)
Definition View := (Module_ * SortMap * OpMap)%type.

Definition default_view (th target : Module_) : TopM View :=
  let* env := get_env in
  let sm := default_sorts env th target in
  ret (target, sm, default_ops env th target sm []).

(** * Token lists of module expressions *)

(** Split a token list at top-level occurrences of [sep]. *)
Definition split_top (toks : list string) (sep : string) : list (list string) :=
  let view_depth t d := if String.eqb t "view" then (d + 1)%Z
                        else if String.eqb t "endv" then (d - 1)%Z else d in
  let '(res, cur, _, _) := fold_left (fun '(res, cur, d, vd) t =>
    let d := depth_after true t d in
    let vd := view_depth t vd in
    if String.eqb t sep && (d =? 0)%Z && (vd =? 0)%Z then (rev cur :: res, [], d, vd)
    else (res, t :: cur, d, vd)) toks ([], [], 0%Z, 0%Z) in
  rev (rev cur :: res).

Definition index_of (t : string) (toks : list string) : option nat :=
  find_index (String.eqb t) toks.

Definition nth_tok (i : nat) (toks : list string) : string := nth i toks "".
Definition last_tok (toks : list string) : string := opt_default "" (last_opt toks).

(** Index of the [)] that closes the first [(], if any. *)
Fixpoint closing (toks : list string) (i : nat) (d : Z) : option nat :=
  match toks with
  | [] => None
  | t :: toks =>
      let d := depth_after false t d in
      if String.eqb t ")" && (d =? 0)%Z then Some i else closing toks (S i) d
  end.

(** Position of the last top-level [*] followed by [(], if the group after
    it ends the expression. *)
Definition find_rename_star (toks : list string) : option nat :=
  if (List.length toks <? 3) || negb (String.eqb (last_tok toks) ")") then None else
  let '(star, _, _) := fold_left (fun '(res, i, d) t =>
    let d := depth_after true t d in
    (if String.eqb t "*" && (d =? 0)%Z && String.eqb (nth_tok (S i) toks) "(" then Some i else res,
     S i, d)) toks (None, 0, 0%Z) in
  match star with
  | Some i =>
      match closing (skipn (S i) toks) (S i) 0 with
      | Some j => if Nat.eqb j (List.length toks - 1) then star else None
      | None => star
      end
  | None => None
  end.

(** Module parameters stand for the module expressions bound to them. *)
Definition subst_params (sc : Scope_) (toks : list string) : list string :=
  flat_map (fun t => opt_default [t] (assoc_str t (sc_params sc))) toks.

(** * Renaming *)

(** Rename sorts and operators of a module ([M * (...)]): renamed sorts
    and every operator whose rank mentions them get fresh copies; rules are
    translated. *)
Definition rename_module (base : Module_) (inner : list string) : TopM Module_ :=
  let name := (m_name base ++ " * (" ++ tok_str inner ++ ")")%string in
  let* known := get_module name in
  match known with Some m => ret m | None =>
  let* env0 := get_env in
  let* (sort_map, op_ren) := foldM (fun '(sort_map, op_ren) item =>
    match index_of "to" item with
    | Some ti =>
        let lhs := slice 1 ti item in
        let rhs := skipn (S ti) item in
        if String.eqb (nth_tok 0 item) "sort" then
          match find_sort_in env0 base (tok_str lhs) with
          | Some s => let* s' := new_sort (tok_str rhs) name in ret (NM.add s s' sort_map, op_ren)
          | None => out ("Warning: renaming: sort not found " ++ tok_str lhs) ;; ret (sort_map, op_ren)
          end
        else if String.eqb (nth_tok 0 item) "op" then
          (* drop an optional rank [: ... -> ...] *)
          let lhs := match index_of ":" lhs with Some ci => firstn ci lhs | None => lhs end in
          ret (sort_map, (strip_parens lhs, strip_parens rhs) :: op_ren)
        else ret (sort_map, op_ren)
    | None => ret (sort_map, op_ren)
    end) (split_top inner ",") (NM.empty SortId, []) in
  let map_s s := opt_default s (nm_get s sort_map) in
  let* (op_map, rev_ops) := foldM (fun '(op_map, ops) o =>
    let* env := get_env in
    let info := env_op env o in
    let new_name := option_map snd (find (fun '(n, _) => strs_eqb n (op_name info)) op_ren) in
    let arity := map map_s (op_arity info) in
    let coar := map_s (op_coarity info) in
    if is_none new_name && nats_eqb arity (op_arity info) && Nat.eqb coar (op_coarity info)
    then ret (op_map, o :: ops) else
    let '(prec, form, standard) :=
      match new_name with
      | Some nm => compute_form nm arity (op_assoc info) (Some (op_prec info)) None
      | None => (op_prec info,
                 map (fun f => match f with FArg p s => FArg p (map_s s) | _ => f end) (op_form info),
                 op_standard info)
      end in
    let* o' := new_op (op_with_rank info (opt_default (op_name info) new_name)
                         arity coar prec form standard) in
    ret (NM.add o o' op_map, o' :: ops)) (m_ops base) (NM.empty OpId, []) in
  let* env := get_env in
  let m := with_header base name (m_imports base) (m_builtins base)
             (option_map map_s (m_principal base)) in
  let m := with_sorts m (map map_s (m_sorts base))
                        (map (fun '(a, b) => (map_s a, map_s b)) (m_subs base)) in
  let m := with_ops m (rev rev_ops) in
  let m := with_vars m (SM.map map_s (m_vars base)) in
  let m := refresh env (with_rules m [] (SM.empty _)) in
  let c := mk_ctx env m in
  let tr := fix tr (t : Term) : Term :=
    match t with
    | TVar x s => TVar x (map_s s)
    | TApp o l _ _ => mk_app c (opt_default o (nm_get o op_map)) (map tr l)
    | TLit _ _ => t
    end in
  (* identities of copied operators *)
  foldM (fun _ '(o, o') =>
    match op_id (env_op env o) with
    | Some id => let info := env_op env o' in set_op o' (op_with_id info (Some (tr id)) (op_idr info))
    | None => ret tt
    end) (NM.elements op_map) tt ;;
  let* m := foldM (fun m r => add_rule m {|
      r_lhs := tr (r_lhs r);
      r_rhs := match r_rhs r with RTerm t => RTerm (tr t) | b => b end;
      r_cond := option_map tr (r_cond r); r_label := r_label r;
      r_idcond := map (map (fun '(x, t) => (x, tr t))) (r_idcond r);
      r_kind := r_kind r; r_origin := r_origin r; r_uid := 0 |}) (m_rules base) m in
  let* env := get_env in
  let m := refresh env m in
  add_module name m ;; ret m
  end.

(** * Views given by the user *)

Definition var_name (t : Term) : option string :=
  match t with TVar x _ => Some x | _ => None end.

(** One item of a view body, given the declared variables (name and theory
    sort name). *)
Definition view_item (th target : Module_) (st : SortMap * OpMap * list (string * string))
    (item : list string) : TopM (SortMap * OpMap * list (string * string)) :=
  let* env := get_env in
  let '(sm, om, vars) := st in
  match item with
  | [] => ret st
  | kw :: _ =>
    if String.eqb kw "sort" then
      match index_of "to" item with
      | Some ti =>
          let a := tok_str (slice 1 ti item) in
          let b := tok_str (skipn (S ti) item) in
          match find_sort_in env target b with
          | Some sb => ret ((a, sb) :: filter (fun '(n, _) => negb (String.eqb n a)) sm, om, vars)
          | None => throw ("view: sort not found " ++ b)
          end
      | None => ret st
      end
    else if str_mem kw ["var"; "vars"] then
      match index_of ":" item with
      | Some ci =>
          let sort := tok_str (skipn (S ci) item) in
          ret (sm, om, fold_left (fun vars v => (v, sort) :: vars) (slice 1 ci item) vars)
      | None => ret st
      end
    else if String.eqb kw "op" then
      match index_of "to" item with
      | Some ti =>
          let lhs := slice 1 ti item in
          let rhs := skipn (S ti) item in
          (* theory side: parse in the theory with view variables *)
          let th_vars := filter_map (fun '(v, sn) =>
            option_map (fun s => (v, s)) (find_sort_in env th sn)) vars in
          let* lps := parse_term th lhs None th_vars in
          match option_map pt_term (hd_error lps) with
          | Some (TApp o args _ _) =>
              (* target side: variables get the mapped sorts *)
              let t_vars := map (fun '(v, s) => (v, map_sort env sm s)) th_vars in
              let* rps := parse_term target rhs None t_vars in
              match rps with
              | rp :: _ =>
                  let* t := convert target (pt_term rp) in
                  ret (sm, (op_key (env_op env o), (filter_map var_name args, t)) :: om, vars)
              | [] => throw ("view: cannot parse " ++ tok_str rhs)
              end
          | _ =>
              (* op names: [op _<_ to _lt_] *)
              let named m n := find (fun o => strs_eqb (op_name (env_op env o)) n) (m_ops m) in
              match named th (strip_parens lhs), named target (strip_parens rhs) with
              | Some o, Some o2 =>
                  let info := env_op env o in
                  let i2 := env_op env o2 in
                  let n := List.length (op_arity info) in
                  let sorts := map (fun i => nth i (op_arity i2) 0) (seq 0 n) in
                  ret (sm, (op_key info, op_image o2 sorts (op_coarity i2)) :: om, vars)
              | _, _ => throw ("view: operator not found " ++ tok_str lhs)
              end
          end
      | None => ret st
      end
    else ret st
  end.

Definition view_body (th target : Module_) (body : list string) : TopM View :=
  let* env := get_env in
  let* (sm, om, _) := foldM (view_item th target) (split_top body ".")
                         (default_sorts env th target, [], []) in
  let* env := get_env in
  ret (target, sm, default_ops env th target sm om).

(** * Elaboration

    These functions call each other through module expressions, whose
    nesting is not bounded by the size of anything at hand, so they take
    fuel. *)

Definition import_words : list string :=
  ["pr"; "protecting"; "ex"; "extending"; "us"; "using"; "inc"; "including"].

(** Items before which BOOL is imported. *)
Definition bool_words : list string :=
  ["op"; "ops"; "let"; "var"; "vars"; "vars-of"; "subsort"; "subsorts"; "eq"; "cq"; "ceq";
   "bq"; "beq"; "cbq"].

(** Set the input for reading a stored body, run, and restore it. *)
Definition with_body {A} (body : list Token) (m : TopM A) : TopM A :=
  let* s := get in
  let saved := s_input s in
  modify (fun s => with_input s {| in_toks := body; in_file := "" |} (s_stack s)) ;;
  let* a := m in
  modify (fun s => with_input s saved (s_stack s)) ;;
  ret a.

(** The sorts [a < b] declared by consecutive groups. *)
Fixpoint sub_pairs (groups : list (list SortId)) : list (SortId * SortId) :=
  match groups with
  | g :: rest => match rest with
                 | g' :: _ => list_prod g g' ++ sub_pairs rest
                 | [] => []
                 end
  | [] => []
  end.

Definition elab_sorts (m : Module_) (names : list string) : TopM Module_ :=
  let* m := foldM (fun m n =>
    let* env := get_env in
    let had_own := existsb (fun s => String.eqb (so_module (env_sort env s)) (m_name m)) (m_sorts m) in
    let* m := add_sort m n in
    ret (if is_none (m_principal m) || negb had_own then with_principal m (last_opt (m_sorts m)) else m))
    names m in
  let* env := get_env in ret (refresh env m).

Definition elab_bsort (m : Module_) (n : string) : TopM Module_ :=
  skip_sexp ;; read_until_dot ;;
  let* m := add_sort m n in
  let id := opt_default 0 (last_opt (m_sorts m)) in
  let key := if String.eqb (m_name m) "QID" then "QId" else n in
  modify (fun s => let e := s_env s in with_env s
    (env_with_sorts e (e_sorts e) (e_nsorts e) (e_universal e) (SM.add key id (e_builtin_sorts e)))) ;;
  let m := with_builtins m (m_builtins m ++ [key]) in
  let m := with_principal m (or_else (m_principal m) (Some id)) in
  let* env := get_env in ret (refresh env m).

(** The rank of an operator: arity tokens and coarity. *)
Definition read_rank : TopM (list string * list string * option string) :=
  let* names := read_until [":"] in
  expect_tok ":" ;;
  let* arity := read_until ["->"] in
  expect_tok "->" ;;
  let* coarity := next_tok in
  ret (names, arity, coarity).

Definition elab_op (m : Module_) (many : bool) : TopM Module_ :=
  let* (name_toks, arity, coarity) := read_rank in
  match coarity with None => ret m | Some coarity =>
  let* attrs := read_opt_attrs in
  read_until_dot ;;
  let* arity := mapM (need_sort m) arity in
  let* coar := need_sort m coarity in
  let names := if many then split_op_names name_toks None else [strip_parens name_toks] in
  let* m := foldM (fun m nm => declare_op m nm arity coar attrs) names m in
  propagate_attrs m
  end.

(** [op-as f : S -> S for t if c .] is treated as a declaration. *)
Definition elab_op_as (m : Module_) : TopM Module_ :=
  out "Warning: operator assertion being treated simply as a declaration" ;;
  let* (name_toks, arity, coarity) := read_rank in
  match coarity with None => ret m | Some coarity =>
  read_until ["["; "."] ;;
  let* attrs := read_opt_attrs in
  read_until_dot ;;
  let* arity := mapM (need_sort m) arity in
  let* coar := need_sort m coarity in
  let* m := declare_op m (strip_parens name_toks) arity coar attrs in
  let* env := get_env in ret (refresh env m)
  end.

Definition elab_let (m : Module_) (env : Env) : TopM Module_ :=
  let* name := next_tok in
  match name with None => ret m | Some name =>
  let* typed := peek_is ":" in
  let* srt := if typed then next_tok ;; next_tok else ret None in
  expect_tok "=" ;;
  let* body := read_until_dot in
  let m := refresh env m in
  let* ps := parse_term m body None [] in
  match ps with
  | [] => no_parse m ("let " ++ name) body ;; ret m
  | pt :: _ =>
      let* rhs := convert m (pt_term pt) in
      let* srt := match srt with Some st => need_sort m st | None => ret (term_sort rhs) end in
      let* m := declare_op m [name] [] srt no_attrs in
      let o := opt_default 0 (last_opt (m_ops m)) in
      let* env := get_env in
      add_rule (refresh env m) (mk_rule (TApp o [] srt false) (RTerm rhs) None None KPlain (m_name m))
  end
  end.

Definition elab_eq (m : Module_) (env : Env) (conditional : bool) : TopM Module_ :=
  let* all := read_until_dot in
  let m := refresh env m in
  match split_top all "=" with
  | lhsT :: _ :: _ =>
      let restT := skipn (S (List.length lhsT)) all in
      let '(rhsT, condT) :=
        match (if conditional then split_top restT "if" else []) with
        | r :: _ :: _ => (r, Some (skipn (S (List.length r)) restT))
        | _ => (restT, None)
        end in
      let* labels := gets s_labels in
      modify (fun s => with_labels s [] (s_next_uid s)) ;;
      let* eqn := parse_equation m lhsT rhsT condT in
      match eqn with
      | Some (lhs, rhs, cond) =>
          add_rule m (mk_rule lhs (RTerm rhs) cond (hd_error labels) KPlain (m_name m))
      | None => ret m
      end
  | _ => out ("Error: bad equation: " ++ tok_str all) ;; ret m
  end.

(** Built-in equation: the left side is OBJ, the right side Lisp code that
    is replaced by a native function. *)
Definition elab_bq (m : Module_) (env : Env) : TopM Module_ :=
  let* lhsT := read_until ["="] in
  expect_tok "=" ;;
  skip_sexp ;;
  read_until_dot ;;
  let m := refresh env m in
  let* ps := parse_term m lhsT None [] in
  match ps with
  | [] => no_parse m "built-in equation" lhsT ;; ret m
  | pt :: _ =>
      let* lhs := convert m (pt_term pt) in
      let key := match lhs with
                 | TApp o _ _ _ => m_name m ++ ":" ++ join "" (op_name (env_op env o))
                 | _ => ""
                 end%string in
      let* builtins := gets s_builtins in
      if SM.mem key builtins
      then add_rule m (mk_rule lhs (RBuiltin key) None None KPlain (m_name m))
      else out ("Warning: no native built-in for " ++ key) ;; ret m
  end.

(** A parameter bound by a view: theory module, actual argument, view. *)
Record Binding := { bd_name : string; bd_arg : list string; bd_view : View }.

Section Elab.
  (** The recursive calls, with less fuel. *)
  Variable eval_modexp : list string -> TopM Module_.
  Variable instantiate : string -> list (list string) -> TopM Module_.
  Variable elab_body : Module_ -> TopM Module_.

  (** Evaluate a module expression. *)
  Definition eval_modexp_step (toks : list string) : TopM Module_ :=
    let* sc := get_scope in
    let toks := strip_parens (subst_params sc toks) in
    (* [M with N1 and N2]: M, sharing N1 and N2 (which we always do) *)
    let toks := hd [] (split_top toks "with") in
    let bad {A} : TopM A := throw ("bad module expression: " ++ tok_str toks) in
    match split_top toks "+" with
    | (_ :: _ :: _) as parts =>
        (* sum: a module importing all parts *)
        let name := join " + " (map tok_str parts) in
        let* known := get_module name in
        match known with Some m => ret m | None =>
        let* m := new_module name "obj" in
        let* m := foldM (fun m p => let* pm := eval_modexp p in import_into m pm "protecting") parts m in
        let* m := finalize_module m in
        add_module name m ;; ret m
        end
    | _ =>
    match find_rename_star toks with
    | Some star =>
        let* base := eval_modexp (firstn star toks) in
        rename_module base (slice (star + 2) (List.length toks - 1) toks)
    | None =>
    if (3 <=? List.length toks) && String.eqb (nth_tok 1 toks) "is" then
      (* [NAME is MODEXP] names a module expression *)
      let* m := eval_modexp (skipn 2 toks) in
      add_module (nth_tok 0 toks) m ;; ret m
    else
    let group := if (4 <=? List.length toks) && String.eqb (nth_tok 0 toks) "(" &&
                    String.eqb (last_tok toks) "]" then closing toks 0 0 else None in
    match group with
    | Some close =>
        if String.eqb (nth_tok (S close) toks) "[" then
          (* [(M * (...))[args]]: instantiate, then rename *)
          let inner := slice 1 close toks in
          let args := split_top (slice (close + 2) (List.length toks - 1) toks) "," in
          match find_rename_star inner with
          | Some star =>
              match firstn star inner with
              | [nm] =>
                  let* inst := instantiate nm args in
                  rename_module inst (slice (star + 2) (List.length inner - 1) inner)
              | _ => bad
              end
          | None => match strip_parens inner with [nm] => instantiate nm args | _ => bad end
          end
        else bad
    | None =>
    match toks with
    | [name] =>
        let* known := get_module name in
        match known with Some m => ret m | None => throw ("undefined module: " ++ name) end
    | name :: open :: rest =>
        if negb (String.eqb open "[") then bad
        else if negb (String.eqb (last_tok rest) "]")
        then throw ("bad module expression " ++ tok_str toks)
        else instantiate name (split_top (removelast rest) ",")
    | [] => bad
    end end end end.

  (** Resolve an actual parameter: a module (default view), a view name, an
      operator, or an inline [view to M is ... endv]. *)
  Definition resolve_view (th : Module_) (arg : list string) : TopM View :=
    let* env := get_env in
    let* s := get in
    let first := nth_tok 0 arg in
    let n := List.length arg in
    if String.eqb first "view" then
      match index_of "to" arg, index_of "is" arg with
      | Some ti, Some ii =>
          let* target := eval_modexp (slice (S ti) ii arg) in
          view_body th target (slice (S ii) (n - 1) arg)
      | Some ti, None =>
          let* target := eval_modexp (slice (S ti) (n - 1) arg) in
          default_view th target
      | _, _ => throw "bad view"
      end
    else if (4 <=? n) && String.eqb first "(" && starts_with "." (last_tok arg) then
      (* an operator as actual parameter: [(op).MOD] *)
      let* target := eval_modexp [str_drop 1 (last_tok arg)] in
      match find (fun o => strs_eqb (op_name (env_op env o)) (slice 1 (n - 2) arg)) (m_ops target) with
      | None => throw ("operator not found: " ++ tok_str arg)
      | Some o2 =>
          let* env_now := get_env in
          match theory_ops env_now th with
          | [] => throw "theory has no operator"
          | o :: _ =>
              let info := env_op env o in
              let i2 := env_op env o2 in
              let co := op_coarity i2 in
              let sorts := map (fun i => nth i (op_arity i2) 0) (seq 0 (List.length (op_arity info))) in
              let name s := so_name (env_sort env s) in
              let sm := (name (op_coarity info), co) :: rev (combine (map name (op_arity info)) sorts) in
              ret (with_principal target (Some co), sm, [(op_key info, op_image o2 sorts co)])
          end
      end
    else
      let named := if Nat.eqb n 1 then sm_get first (s_views s) else None in
      match named with
      | Some v =>
          let* target := eval_modexp (tokenize_str (v_to v)) in
          view_body th target (map t_text (v_body v))
      | None =>
          if Nat.eqb n 1 && starts_with "%sort:" first then
            (* a sort of the module under construction *)
            let* sc := get_scope in
            match sc_mod sc, parse_N (str_drop 6 first) with
            | Some cm, Some id =>
                let id := N.to_nat id in
                let target := with_name (with_principal cm (Some id)) (m_name cm ++ "%" ++ show_nat id) in
                ret (target, map (fun s => (so_name (env_sort env s), id)) (theory_sorts env th), [])
            | _, _ => throw "sort actual outside a module"
            end
          else let* target := eval_modexp arg in default_view th target
      end.

  (** Import the actual module of a parameter, seen through its view:
      operators of the theory become aliases for their images.  Returns the
      module and the name standing for the parameter. *)
  Definition import_binding (inst_name : string) (params : list (string * string))
      (m : Module_) (b : Binding) : TopM (Module_ * string) :=
    let '(actual, sm, om) := bd_view b in
    let* th := eval_modexp (tokenize_str (opt_default "" (assoc_str (bd_name b) params))) in
    let* alias_ops := foldM (fun acc '(key, image) =>
      foldM (fun acc o =>
        let* env := get_env in
        let info := env_op env o in
        if String.eqb (op_key info) key then
          let ms := map_sort env sm in
          let form := map (fun f => match f with FArg p s => FArg p (ms s) | _ => f end) (op_form info) in
          let info := op_with_rank info (op_name info) (map ms (op_arity info)) (ms (op_coarity info))
                        (op_prec info) form (op_standard info) in
          let* o' := new_op (op_as_alias info inst_name image) in
          ret (acc ++ [o'])
        else ret acc) (m_ops th) acc) om [] in
    let* env := get_env in
    let principal := match theory_sorts env th with
                     | ps :: _ => assoc_str (so_name (env_sort env ps)) sm
                     | [] => None
                     end in
    let img_name := ("%" ++ tok_str (bd_arg b))%string in
    let img := with_header (with_ops actual (m_ops actual ++ alias_ops)) img_name
                 (m_imports actual ++ [("protecting", m_name actual)]) (m_builtins actual)
                 (or_else principal (m_principal actual)) in
    let img := refresh env img in
    add_module img_name img ;;
    let* m := import_into m img "protecting" in
    ret (m, img_name).

  (** Instantiate a parameterized module template with actual arguments. *)
  Definition instantiate_step (name : string) (args : list (list string)) : TopM Module_ :=
    let* sc0 := get_scope in
    let* s := get in
    (* a sort of the module under construction may be an actual parameter *)
    let sort_arg a :=
      match a, sc_mod sc0 with
      | [x], Some cm =>
          if SM.mem x (e_modules (s_env s)) || SM.mem x (s_views s) then a else
          match find_sort_in (s_env s) cm x with
          | Some id => ["%sort:" ++ show_nat id]%string
          | None => a
          end
      | _, _ => a
      end in
    let args := map (fun a => sort_arg (subst_params sc0 a)) args in
    match sm_get name (s_templates s) with
    | None => throw ("undefined parameterized module: " ++ name)
    | Some tmpl =>
    let params := tm_params tmpl in
    if negb (Nat.eqb (List.length params) (List.length args))
    then throw ("wrong number of parameters for " ++ name) else
    let inst_name := (name ++ "[" ++ join ", " (map tok_str args) ++ "]")%string in
    let* known := get_module inst_name in
    match known with Some m => ret m | None =>
    let* bindings := mapM (fun '((pname, th_name), arg) =>
      let* th := eval_modexp (tokenize_str th_name) in
      let* v := resolve_view th arg in
      ret {| bd_name := pname; bd_arg := arg; bd_view := v |}) (combine params args) in
    (* elaborate the body under the bindings *)
    let* saved_scope := get_scope in
    let* m := with_body (tm_body tmpl) (
      let* m := new_module inst_name (tm_kind tmpl) in
      let* (m, aliases, substs) := foldM (fun '(m, aliases, substs) b =>
        let* (m, img_name) := import_binding inst_name params m b in
        let '(_, sm, _) := bd_view b in
        let aliases := fold_left (fun l '(sn, id) =>
          (sn, id) :: ((sn ++ "." ++ bd_name b)%string, id) :: l) sm aliases in
        ret (m, aliases, (bd_name b, [img_name]) :: substs)) bindings (m, [], []) in
      set_scope {| sc_alias := aliases ++ sc_alias saved_scope; sc_params := substs; sc_mod := None |} ;;
      let* res := catch (let* m := elab_body m in ret (Some m))
                    (fun e => out ("Error: in instance " ++ inst_name ++ ": " ++ e) ;; ret None) in
      set_scope saved_scope ;;
      ret res) in
    match m with
    | None => throw ("cannot instantiate " ++ inst_name)
    | Some m =>
        (* view aliases are only visible while elaborating the body *)
        let* env := get_env in
        let m := with_ops m (filter (fun o => is_none (op_alias (env_op env o))) (m_ops m)) in
        let* m := ensure_bool m in
        let* m := finalize_module m in
        add_module inst_name m ;; ret m
    end end end.

  (** One module item (also used at top level for an open module). *)
  Definition elab_item (m0 : Module_) (tok : Token) : TopM Module_ :=
    let t := t_text tok in
    let is_tok := str_mem t in
    let* m := if is_tok bool_words then ensure_bool m0 else ret m0 in
    let* env := get_env in
    skip_tok ;;
    let* sc := get_scope in
    set_scope {| sc_alias := sc_alias sc; sc_params := sc_params sc; sc_mod := Some m |} ;;
    if is_tok import_words then
      let* me := read_until_dot in
      let* imp := eval_modexp me in
      import_into m imp t
    else if is_tok ["sort"; "sorts"] then
      let* names := read_until_dot in elab_sorts m names
    else if is_tok ["psort"; "principal-sort"] then
      let* names := read_until_dot in
      match names with
      | n :: _ => let* s := find_sort m n in ret (with_principal m s)
      | [] => ret m
      end
    else if is_tok ["bsort"] then
      let* n := next_tok in
      match n with Some n => elab_bsort m n | None => ret m end
    else if is_tok ["subsort"; "subsorts"] then
      let* toks := read_until_dot in
      let* groups := mapM (mapM (need_sort m)) (split_top toks "<") in
      let pair_eqb '(a, b) '(a', b') := Nat.eqb a a' && Nat.eqb b b' in
      let* env := get_env in
      ret (refresh env (with_sorts m (m_sorts m) (add_new pair_eqb (m_subs m) (sub_pairs groups))))
    else if is_tok ["op"; "ops"] then elab_op m (is_tok ["ops"])
    else if is_tok ["var"; "vars"] then
      let* names := read_until [":"] in
      expect_tok ":" ;;
      let* st := read_until_dot in
      let* s := need_sort m (tok_str st) in
      ret (with_vars m (add_vars (m_vars m) (map (fun n => (n, s)) names)))
    else if is_tok ["let"] then elab_let m env
    else if is_tok ["eq"; "cq"; "ceq"] then elab_eq m env (negb (is_tok ["eq"]))
    else if is_tok ["bq"; "beq"; "cbq"; "cbeq"] then elab_bq m env
    else if is_tok ["["] then
      let* lbl := read_until ["]"] in
      expect_tok "]" ;;
      modify (fun s => with_labels s lbl (s_next_uid s)) ;; ret m
    else if is_tok ["---"; "***"] then skip_comment tok ;; ret m
    else if is_tok ["--->"; "***>"] then
      let* txt := skip_comment tok in out (t ++ txt) ;; ret m
    else if is_tok ["ev"; "eval"] then skip_sexp ;; ret m
    else if is_tok ["parse"] then read_until_dot ;; ret m
    else if is_tok ["."] then ret m
    else if is_tok ["vars-of"] then
      let* me := read_until_dot in
      let* srcs := match me with
        | [] => let* s := get in
                ret (filter_map (fun '(_, n) => sm_get n (e_modules (s_env s))) (m_imports m))
        | _ => let* src := eval_modexp me in ret [src]
        end in
      ret (with_vars m (fold_left (fun vs src => add_vars vs (SM.elements (m_vars src))) srcs (m_vars m)))
    else if is_tok ["op-as"] then elab_op_as m
    else if is_tok ["dfn"; "define"] then
      (* [dfn NAME is MODEXP .]: protecting MODEXP * (sort principal to NAME) *)
      let* nm := next_tok in
      match nm with None => ret m | Some nm =>
      expect_tok "is" ;;
      let* me := read_until_dot in
      let* base := eval_modexp me in
      match m_principal base with
      | None => throw "dfn: module has no principal sort"
      | Some ps =>
          let* env := get_env in
          let* ren := rename_module base ["sort"; so_name (env_sort env ps); "to"; nm] in
          import_into m ren "protecting"
      end
      end
    else if is_tok ["as"] then
      read_until_dot ;; out ("Warning: '" ++ t ++ "' not supported yet (ignored)") ;; ret m
    else throw ("unexpected token in module: " ++ t).

  (** Module items until the closing keyword; an item with an error is
      reported and skipped. *)
  Definition elab_body_step (m : Module_) : TopM Module_ :=
    let* tok := cur_token in
    match tok with
    | None => ret m
    | Some tok =>
        if str_mem (t_text tok) ["endo"; "endth"; "jbo"; "ht"] then skip_tok ;; ret m else
        let* m := catch (elab_item m tok)
                    (fun e => out ("Error: " ++ e) ;; skip_tok ;; read_until_dot ;; ret m) in
        elab_body m
    end.
End Elab.

(** The knot: module expressions, instances and module bodies. *)
Record Elaborator := {
  el_modexp : list string -> TopM Module_;
  el_instance : string -> list (list string) -> TopM Module_;
  el_body : Module_ -> TopM Module_
}.

Fixpoint elaborator (fuel : nat) : Elaborator :=
  match fuel with
  | 0 => {| el_modexp := fun _ => throw "out of fuel"; el_instance := fun _ _ => throw "out of fuel";
            el_body := fun _ => throw "out of fuel" |}
  | S fuel =>
      let el (_ : unit) := elaborator fuel in
      {| el_modexp := fun toks =>
           let el := el tt in eval_modexp_step (el_modexp el) (el_instance el) toks;
         el_instance := fun name args =>
           let el := el tt in instantiate_step (el_modexp el) (el_body el) name args;
         el_body := fun m =>
           let el := el tt in elab_body_step (el_modexp el) (el_body el) m |}
  end.

Definition eval_modexp (toks : list string) : TopM Module_ :=
  let* fuel := gets s_fuel in el_modexp (elaborator fuel) toks.
Definition elab_body (m : Module_) : TopM Module_ :=
  let* fuel := gets s_fuel in el_body (elaborator fuel) m.

(** * Module and view definitions *)

(** [[ X :: TH , Y Z :: TH2 ]] *)
Definition read_params : TopM (list (string * string)) :=
  expect_tok "[" ;;
  let* toks := read_until ["]"] in
  expect_tok "]" ;;
  ret (flat_map (fun part =>
    let part := if str_mem (nth_tok 0 part) import_words then tl part else part in
    match index_of "::" part with
    | Some ci => map (fun n => (n, tok_str (skipn (S ci) part))) (firstn ci part)
    | None => []
    end) (split_top toks ",")).

Definition read_opt_params : TopM (list (string * string)) :=
  let* b := peek_is "[" in if b then read_params else ret [].

Definition rule_line : string := "==========================================".

(** A copy of theory [th] whose own sorts and operators belong to the
    parameter [pname] (re-elaborated from the theory's template). *)
Definition param_copy (th : Module_) (pname : string) : TopM Module_ :=
  let* s := get in
  match sm_get (m_name th) (s_templates s) with
  | None => ret th
  | Some tmpl =>
      let key := (pname ++ "::" ++ m_name th ++ "#" ++ show_nat (s_next_uid s))%string in
      let* pm := with_body (tm_body tmpl) (
        let* pm := new_module pname (tm_kind tmpl) in
        let* pm := elab_body pm in
        finalize_module pm) in
      ret (with_name pm key)
  end.

Definition define_module (kind : string) : TopM unit :=
  let* name := next_tok in
  match name with None => ret tt | Some name =>
  let* params := read_opt_params in
  expect_tok "is" ;;
  out rule_line ;;
  out (kind ++ " " ++ name) ;;
  let* known := get_module name in
  (if is_some known
   then out ("Warning: redefining module " ++ name) ;; modify (fun s => with_memo s (SM.empty _))
   else ret tt) ;;
  let* start := get_toks in
  let* m := new_module name kind in
  let* saved_scope := get_scope in
  let* (m, substs) := foldM (fun '(m, substs) '(pname, th_name) =>
    let* th := eval_modexp (tokenize_str th_name) in
    let* pm := param_copy th pname in
    add_module (m_name pm) pm ;;
    let* m := import_into m pm "protecting" in
    ret (m, (pname, [m_name pm]) :: substs)) params (m, []) in
  set_scope {| sc_alias := sc_alias saved_scope; sc_params := substs ++ sc_params saved_scope;
               sc_mod := sc_mod saved_scope |} ;;
  let* m := catch (elab_body m) (fun e => set_scope saved_scope ;; throw e) in
  set_scope saved_scope ;;
  let* m := ensure_bool m in
  let* m := finalize_module m in
  let* rest := get_toks in
  let tmpl := {| tm_kind := kind; tm_params := params;
                 tm_body := firstn (List.length start - List.length rest) start |} in
  add_module name m ;;
  modify (fun s => with_cur (with_tables s (SM.add name tmpl (s_templates s)) (s_views s) (s_retracts s))
                            (Some name))
  end.

(** [view NAME from TH to M is ... endv] or [view NAME of M as TH is ... endv] *)
Definition define_view : TopM unit :=
  let* name := next_tok in
  match name with None => ret tt | Some name =>
  let* toks := read_until ["is"; "endv"] in
  let to_mod :=
    match index_of "from" toks, index_of "to" toks with
    | Some _, Some ti => tok_str (skipn (S ti) toks)
    | _, _ => match index_of "of" toks, index_of "as" toks with
              | Some oi, Some ai => tok_str (slice (S oi) ai toks)
              | _, _ => ""
              end
    end in
  out rule_line ;;
  out ("view " ++ name) ;;
  let* has_body := peek_is "is" in
  let* body := if has_body then
      skip_tok ;;
      let* start := get_toks in
      read_until ["endv"; "weiv"; "endview"] ;;
      let* rest := get_toks in
      ret (firstn (List.length start - List.length rest) start)
    else ret [] in
  skip_tok ;;
  modify (fun s => with_tables s (s_templates s)
    (SM.add name {| v_to := to_mod; v_body := body |} (s_views s)) (s_retracts s))
  end.

(** * Reduction *)

Definition current_module : TopM (option Module_) :=
  let* s := get in
  ret (or_else (s_open s)
         match s_cur s with Some n => sm_get n (e_modules (s_env s)) | None => None end).

Definition need_current : TopM Module_ :=
  let* o := current_module in
  match o with Some m => ret m | None => throw "no current module" end.

(** Longest derivation that is certified. *)
Definition cert_max : N := 20000.

Definition show_length {A} (l : list A) : string := show_nat (List.length l).

(** Export the recorded steps, run the checker and report. *)
Definition certificate_line (c : Ctx) (start result : Term) (st : RState) : string :=
  if rs_overflow st then "certificate: skipped (trace limit)" else
  let n := fold_left (fun n cr => n + N.of_nat (List.length (cr_steps cr)))%N (rs_conds st) (rs_nsteps st) in
  if (cert_max <? n)%N then "certificate: skipped (" ++ show_N n ++ " steps)" else
  match export_cert c start result st with
  | inl e => "certificate: not produced (" ++ e ++ ")"
  | inr (sg, E, cert) =>
      if Logic.check sg E cert then
        "certificate: checked (" ++ show_length (Logic.c_steps cert) ++ " steps, " ++
        show_length (Logic.c_conds cert) ++ " conditions, " ++
        show_length (Logic.c_trusted cert) ++ " trusted built-in equations)"
      else "certificate: REJECTED"
  end%string.

Definition trace_line (c : Ctx) (st : Step) : string :=
  let label := match nth_error (m_rules (c_mod c)) (st_rule st) with
               | Some r => r_label r
               | None => None
               end in
  ("  [" ++ opt_default (show_nat (st_rule st)) label ++ "] " ++
   print_term c (st_redex st) ++ " ---> " ++ print_term c (st_contractum st))%string.

(** Read and announce a reduction; [run_pending] does the work. *)
Definition do_reduce : TopM unit :=
  let* given := peek_is "in" in
  let* me := if given then
      skip_tok ;; let* me := read_until [":"] in expect_tok ":" ;; ret (Some me)
    else ret None in
  let* toks := read_until_dot in
  let* m := match me with Some me => eval_modexp me | None => need_current end in
  let* s := get in
  let m := refresh (s_env s) m in
  let opened := is_some (s_open s) in
  (if given && negb opened then modify (fun s => with_cur s (Some (m_name m))) else ret tt) ;;
  out rule_line ;;
  let* ps := parse_term m toks None [] in
  match ps with
  | [] =>
      let err := ("err!!(" ++ tok_str toks ++ ")")%string in
      no_parse m "this term" toks ;;
      out "No successful parse for the input: " ;;
      out (tok_str toks) ;;
      out ("reduce in " ++ m_name m ++ " : " ++ err) ;;
      out "rewrites: 0" ;;
      out ("result Err: " ++ err)
  | pt :: _ =>
      let* t := convert m (pt_term pt) in
      let* s := get in
      let c := mk_ctx (s_env s) m in
      out ("reduce in " ++ m_name m ++ " : " ++ print_term c (pt_term pt)) ;;
      (* the open module may have extra equations: its values are kept apart *)
      let memo_key := if negb given && opened then "%" else m_name m in
      modify (fun s => with_pending s (Some {| pd_ctx := c; pd_term := t; pd_memo := memo_key |}))
  end.

(** Run an announced reduction and print the result. *)
Definition run_pending (p : Pending) : TopM unit :=
  let c := pd_ctx p in
  let t := pd_term p in
  let* s := get in
  let memo := opt_default (NM.empty _) (sm_get (pd_memo p) (s_memo s)) in
  let builtins nm := sm_get nm (s_builtins s) in
  let res := reduce_term c builtins (s_fuel s) t (s_trace s || s_certify s) memo in
  let st := match res with ROk _ st | RErr _ st => st end in
  modify (fun s => with_pending (with_memo s (SM.add (pd_memo p) (rs_memo st) (s_memo s))) None) ;;
  (if s_trace s then foldM (fun _ step => out (trace_line c step)) (rev' (rs_steps st)) tt
   else ret tt) ;;
  match res with
  | ROk nf _ =>
      out ("rewrites: " ++ show_N (rs_rewrites st)) ;;
      out ("result " ++ sort_name c (term_sort nf) ++ ": " ++ print_term c nf) ;;
      if s_certify s then out (certificate_line c t nf st) else ret tt
  | RErr e _ =>
      out ("Error: " ++ e ++ " (after " ++ show_N (rs_rewrites st) ++ " rewrites)")
  end.

(** * Commands *)

(** Commands after which stored [memo] values are still right. *)
Definition memo_safe : list string :=
  ["reduce"; "red"; "***"; "---"; "***>"; "--->"; "obj"; "th"; "view"; "open"; "close";
   "op"; "ops"; "var"; "vars"; "sort"; "sorts"].

(** Module items accepted at top level while a module is open. *)
Definition open_items : list string :=
  import_words ++ ["op"; "ops"; "var"; "vars"; "eq"; "cq"; "ceq"; "let"; "sort"; "sorts";
                   "subsort"; "subsorts"; "["; "vars-of"; "bq"].

Definition read_line_rest (tok : Token) : TopM string :=
  let* toks := get_toks in
  set_toks (skip_line (t_line tok) toks) ;; ret (rest_of_line_trimmed tok).

(** How files are found: from the name of the including file and the path as
    written to an error message, or the file's name and contents. *)
Definition ReadFile := string -> string -> string + (string * list ascii).

(** Start reading a file; the current input is resumed after it. *)
Definition start_file (read : ReadFile) (path : string) : TopM unit :=
  let* s := get in
  match read (in_file (s_input s)) path with
  | inl e => throw e
  | inr (name, text) =>
      modify (fun s => with_input s {| in_toks := tokenize text; in_file := name |}
                                    (s_input s :: s_stack s))
  end.

(** Resume the including file, if any. *)
Definition end_file : TopM unit :=
  modify (fun s => match s_stack s with
                   | i :: stack => with_input s i stack
                   | [] => with_input s empty_input []
                   end).

Definition make_module : TopM unit :=
  let* name := next_tok in
  match name with None => ret tt | Some name =>
  read_opt_params ;;
  expect_tok "is" ;;
  let* me := read_until ["endm"] in
  expect_tok "endm" ;;
  out rule_line ;;
  out ("make " ++ name) ;;
  let* base := eval_modexp me in
  let* m := new_module name "obj" in
  let* m := import_into m base "protecting" in
  let* m := finalize_module m in
  add_module name m ;;
  modify (fun s => with_cur s (Some name))
  end.

Definition open_module (store_back : bool) : TopM unit :=
  let* me := read_until_dot in
  let* m := match me with [] => need_current | _ => eval_modexp me end in
  out rule_line ;;
  out ("open " ++ tok_str me) ;;
  modify (fun s =>
    let memo := opt_default (NM.empty _) (sm_get (m_name m) (s_memo s)) in
    with_open (with_memo s (SM.add "%" memo (s_memo s))) (Some m) (if store_back then m_name m else "")).

Definition close_module : TopM unit :=
  out rule_line ;;
  out "close" ;;
  let* s := get in
  let store_back := negb (String.eqb (s_open_name s) "") in
  modify (fun s => with_memo s (if store_back then SM.empty _ else SM.remove "%" (s_memo s))) ;;
  match s_open s with
  | None => out "Warning: no module open"
  | Some m =>
      (if store_back then let* m := finalize_module m in add_module (s_open_name s) m else ret tt) ;;
      modify (fun s => with_open s None (s_open_name s))
  end.

(** Execute one command; the result says whether to go on with this file. *)
Definition command (read : ReadFile) (tok : Token) : TopM bool :=
  let t := t_text tok in
  let is_tok := str_mem t in
  let skip_dot := skip_tok ;; read_until_dot ;; ret true in
  (if is_tok memo_safe then ret tt else modify (fun s => with_memo s (SM.empty _))) ;;
  if is_tok ["obj"; "object"] then skip_tok ;; define_module "obj" ;; ret true
  else if is_tok ["th"; "theory"] then skip_tok ;; define_module "th" ;; ret true
  else if is_tok ["view"] then skip_tok ;; define_view ;; ret true
  else if is_tok ["make"] then skip_tok ;; make_module ;; ret true
  else if is_tok ["reduce"; "red"] then skip_tok ;; do_reduce ;; ret true
  else if is_tok ["open"; "openr"] then skip_tok ;; open_module (is_tok ["openr"]) ;; ret true
  else if is_tok ["close"] then skip_tok ;; close_module ;; ret true
  else if is_tok ["in"; "input"] then
    skip_tok ;; let* path := read_line_rest tok in start_file read path ;; ret true
  else if is_tok ["q"; "quit"; "eof"] then ret false
  else if is_tok ["---"; "***"] then skip_tok ;; skip_comment tok ;; ret true
  else if is_tok ["--->"; "***>"] then
    skip_tok ;; let* txt := skip_comment tok in out rule_line ;; out (t ++ txt) ;; ret true
  else if is_tok ["ev"; "eval"; "evq"; "eval-quiet"] then skip_tok ;; skip_sexp ;; ret true
  else if is_tok ["select"] then
    skip_tok ;;
    let* me := read_until_dot in
    let* m := eval_modexp me in
    modify (fun s => with_cur s (Some (m_name m))) ;; ret true
  else if is_tok ["show"; "sh"; "set"; "do"; "compile"; "run"; "call-that"; "test"; "parse"] then skip_dot
  else if is_tok ["start"; "apply"] then
    skip_dot ;;
    out rule_line ;;
    out (t ++ ": proof-score commands are not supported yet") ;; ret true
  else if is_tok ["."] then skip_tok ;; ret true
  else if is_tok ["rl"; "red-loop"; "cd"; "ls"; "pwd"] then skip_tok ;; read_line_rest tok ;; ret true
  else
    let* s := get in
    match s_open s with
    | Some m =>
        if is_tok open_items then
          out rule_line ;;
          let* m := elab_item eval_modexp m tok in
          modify (fun s => with_open s (Some (refresh (s_env s) m)) (s_open_name s)) ;; ret true
        else throw ("unexpected input: " ++ t)
    | None => throw ("unexpected input: " ++ t)
    end.

(** * Running *)

(** Run one command (or the reduction announced by the last one), or leave
    a file at its end.  An error abandons the rest of the current file, as
    in the Lisp system. *)
Definition run_command (read : ReadFile) : TopM unit :=
  let* s := get in
  match s_pending s with Some p => run_pending p | None =>
  let* tok := cur_token in
  match tok with
  | None => end_file
  | Some tok =>
      let* go_on := catch (command read tok) (fun e => out ("Error: " ++ e) ;; ret false) in
      if go_on then ret tt else end_file
  end end.

(** Nothing left to read? *)
Definition finished (s : TopState) : bool := is_nil (s_stack s).

(** Collected output, in order, and a state without it. *)
Definition take_output (io : IOState) : list string * IOState :=
  (rev' (io_out io), {| io_scope := io_scope io; io_out := [] |}).
