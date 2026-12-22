(** The state of the OBJ3 top level, and the operations on it below module
    expressions and commands: reading tokens, sorts and operators, parsing
    terms and equations, theory rules, identity completion, imports.
    Corresponds to [top/top.lsp], [top/module_parse.lsp] and
    [top/module_eval.lsp].

    The interpreter is a pure function.  Output is collected in the state
    and files are read through a function supplied by the caller. *)

From Stdlib Require Import List String Ascii Bool Arith NArith ZArith.
From Obj3 Require Import Util Core.Basic Core.Match Core.Rewrite.
From Obj3 Require Import Front.Lexer Front.Print Front.Parser Front.Module.
Import ListNotations.
Local Open Scope string_scope.
Local Open Scope list_scope.
Local Open Scope nat_scope.

(** * State *)

(** The tokens still to read, and the file they came from. *)
Record Input := { in_toks : list Token; in_file : string }.

(** Source of a module, kept so that a parameterized module can be
    re-elaborated for each instance. *)
Record Template := {
  tm_kind : string;
  tm_params : list (string * string);   (* (param name, theory modexp text) *)
  tm_body : list Token
}.

Record ViewDef := { v_to : string; v_body : list Token }.

(** A reduction that has been announced but not run yet. *)
Record Pending := {
  pd_ctx : Ctx;
  pd_term : Term;
  pd_memo : string                      (* where its [memo] values are kept *)
}.

Record TopState := {
  s_env : Env;
  s_input : Input;
  s_stack : list Input;                 (* files that included this one *)
  s_cur : option string;
  s_open : option Module_;
  s_open_name : string;                 (* for [openr]: store back on close *)
  s_include_bool : bool;
  s_labels : list string;
  s_next_uid : nat;
  s_templates : SM.t Template;
  s_views : SM.t ViewDef;
  s_retracts : NM.t (NM.t OpId);
  s_trace : bool;
  s_certify : bool;
  s_quiet : bool;
  (** [memo] constants already computed, by module; any command that could
      change the equations clears it *)
  s_memo : SM.t (NM.t Term);
  (** Reductions run as a step of their own, so that the caller can show
      what is being reduced before a long computation. *)
  s_pending : option Pending;
  s_builtins : SM.t BuiltinFn;
  (** fuel for reductions and for nested module expressions *)
  s_fuel : nat
}.

(** What is in scope while a module body is elaborated. *)
Record Scope_ := {
  sc_alias : list (string * SortId);         (* parameter sorts bound by a view *)
  sc_params : list (string * list string);   (* parameter to module expression *)
  sc_mod : option Module_                    (* the module under construction *)
}.

Definition empty_scope : Scope_ := {| sc_alias := []; sc_params := []; sc_mod := None |}.

(** Scope and output live outside [TopState] because, as in the Lean port,
    they are not rolled back when an error is caught. *)
Record IOState := { io_scope : Scope_; io_out : list string (* latest first *) }.

Definition empty_input : Input := {| in_toks := []; in_file := "" |}.

Definition init_top (builtins : SM.t BuiltinFn) (fuel : nat) : TopState := {|
  s_env := empty_env; s_input := empty_input; s_stack := []; s_cur := None; s_open := None;
  s_open_name := ""; s_include_bool := false; s_labels := []; s_next_uid := 1;
  s_templates := SM.empty _; s_views := SM.empty _; s_retracts := NM.empty _;
  s_trace := false; s_certify := false; s_quiet := true; s_memo := SM.empty _;
  s_pending := None; s_builtins := builtins; s_fuel := fuel |}.

Definition init_io : IOState := {| io_scope := empty_scope; io_out := [] |}.

(** ** Updates *)

Definition with_env (s : TopState) env : TopState := {|
  s_env := env; s_input := s_input s; s_stack := s_stack s; s_cur := s_cur s;
  s_open := s_open s; s_open_name := s_open_name s; s_include_bool := s_include_bool s;
  s_labels := s_labels s; s_next_uid := s_next_uid s; s_templates := s_templates s;
  s_views := s_views s; s_retracts := s_retracts s; s_trace := s_trace s;
  s_certify := s_certify s; s_quiet := s_quiet s; s_memo := s_memo s;
  s_pending := s_pending s; s_builtins := s_builtins s; s_fuel := s_fuel s |}.

Definition with_input (s : TopState) input stack : TopState := {|
  s_env := s_env s; s_input := input; s_stack := stack; s_cur := s_cur s;
  s_open := s_open s; s_open_name := s_open_name s; s_include_bool := s_include_bool s;
  s_labels := s_labels s; s_next_uid := s_next_uid s; s_templates := s_templates s;
  s_views := s_views s; s_retracts := s_retracts s; s_trace := s_trace s;
  s_certify := s_certify s; s_quiet := s_quiet s; s_memo := s_memo s;
  s_pending := s_pending s; s_builtins := s_builtins s; s_fuel := s_fuel s |}.

Definition with_cur (s : TopState) cur : TopState := {|
  s_env := s_env s; s_input := s_input s; s_stack := s_stack s; s_cur := cur;
  s_open := s_open s; s_open_name := s_open_name s; s_include_bool := s_include_bool s;
  s_labels := s_labels s; s_next_uid := s_next_uid s; s_templates := s_templates s;
  s_views := s_views s; s_retracts := s_retracts s; s_trace := s_trace s;
  s_certify := s_certify s; s_quiet := s_quiet s; s_memo := s_memo s;
  s_pending := s_pending s; s_builtins := s_builtins s; s_fuel := s_fuel s |}.

Definition with_open (s : TopState) m name : TopState := {|
  s_env := s_env s; s_input := s_input s; s_stack := s_stack s; s_cur := s_cur s;
  s_open := m; s_open_name := name; s_include_bool := s_include_bool s;
  s_labels := s_labels s; s_next_uid := s_next_uid s; s_templates := s_templates s;
  s_views := s_views s; s_retracts := s_retracts s; s_trace := s_trace s;
  s_certify := s_certify s; s_quiet := s_quiet s; s_memo := s_memo s;
  s_pending := s_pending s; s_builtins := s_builtins s; s_fuel := s_fuel s |}.

Definition with_labels (s : TopState) labels uid : TopState := {|
  s_env := s_env s; s_input := s_input s; s_stack := s_stack s; s_cur := s_cur s;
  s_open := s_open s; s_open_name := s_open_name s; s_include_bool := s_include_bool s;
  s_labels := labels; s_next_uid := uid; s_templates := s_templates s;
  s_views := s_views s; s_retracts := s_retracts s; s_trace := s_trace s;
  s_certify := s_certify s; s_quiet := s_quiet s; s_memo := s_memo s;
  s_pending := s_pending s; s_builtins := s_builtins s; s_fuel := s_fuel s |}.

Definition with_tables (s : TopState) templates views retracts : TopState := {|
  s_env := s_env s; s_input := s_input s; s_stack := s_stack s; s_cur := s_cur s;
  s_open := s_open s; s_open_name := s_open_name s; s_include_bool := s_include_bool s;
  s_labels := s_labels s; s_next_uid := s_next_uid s; s_templates := templates;
  s_views := views; s_retracts := retracts; s_trace := s_trace s;
  s_certify := s_certify s; s_quiet := s_quiet s; s_memo := s_memo s;
  s_pending := s_pending s; s_builtins := s_builtins s; s_fuel := s_fuel s |}.

Definition with_memo (s : TopState) memo : TopState := {|
  s_env := s_env s; s_input := s_input s; s_stack := s_stack s; s_cur := s_cur s;
  s_open := s_open s; s_open_name := s_open_name s; s_include_bool := s_include_bool s;
  s_labels := s_labels s; s_next_uid := s_next_uid s; s_templates := s_templates s;
  s_views := s_views s; s_retracts := s_retracts s; s_trace := s_trace s;
  s_certify := s_certify s; s_quiet := s_quiet s; s_memo := memo;
  s_pending := s_pending s; s_builtins := s_builtins s; s_fuel := s_fuel s |}.

Definition with_pending (s : TopState) pending : TopState := {|
  s_env := s_env s; s_input := s_input s; s_stack := s_stack s; s_cur := s_cur s;
  s_open := s_open s; s_open_name := s_open_name s; s_include_bool := s_include_bool s;
  s_labels := s_labels s; s_next_uid := s_next_uid s; s_templates := s_templates s;
  s_views := s_views s; s_retracts := s_retracts s; s_trace := s_trace s;
  s_certify := s_certify s; s_quiet := s_quiet s; s_memo := s_memo s;
  s_pending := pending; s_builtins := s_builtins s; s_fuel := s_fuel s |}.

(** The state for the user's files, once the prelude has been read. *)
Definition after_prelude (s : TopState) (trace certify : bool) : TopState := {|
  s_env := s_env s; s_input := s_input s; s_stack := s_stack s; s_cur := None;
  s_open := s_open s; s_open_name := s_open_name s; s_include_bool := true;
  s_labels := s_labels s; s_next_uid := s_next_uid s; s_templates := s_templates s;
  s_views := s_views s; s_retracts := s_retracts s; s_trace := trace;
  s_certify := certify; s_quiet := false; s_memo := s_memo s;
  s_pending := s_pending s; s_builtins := s_builtins s; s_fuel := s_fuel s |}.

Definition env_with_sorts (e : Env) sorts n universal builtin : Env := {|
  e_sorts := sorts; e_nsorts := n; e_ops := e_ops e; e_nops := e_nops e;
  e_modules := e_modules e; e_universal := universal; e_builtin_sorts := builtin |}.
Definition env_with_ops (e : Env) ops n : Env := {|
  e_sorts := e_sorts e; e_nsorts := e_nsorts e; e_ops := ops; e_nops := n;
  e_modules := e_modules e; e_universal := e_universal e; e_builtin_sorts := e_builtin_sorts e |}.
Definition env_with_modules (e : Env) modules : Env := {|
  e_sorts := e_sorts e; e_nsorts := e_nsorts e; e_ops := e_ops e; e_nops := e_nops e;
  e_modules := modules; e_universal := e_universal e; e_builtin_sorts := e_builtin_sorts e |}.

(** * The monad: state, errors that roll the state back, and output *)

Inductive TRes (A : Type) :=
| TOk (a : A) (s : TopState) (io : IOState)
| TErr (e : string) (io : IOState).
Arguments TOk {A}. Arguments TErr {A}.

Definition TopM (A : Type) := TopState -> IOState -> TRes A.

Definition ret {A} (a : A) : TopM A := fun s io => TOk a s io.
Definition bind {A B} (m : TopM A) (f : A -> TopM B) : TopM B :=
  fun s io => match m s io with
              | TOk a s io => f a s io
              | TErr e io => TErr e io
              end.
Definition throw {A} (e : string) : TopM A := fun _ io => TErr e io.
Definition catch {A} (m : TopM A) (h : string -> TopM A) : TopM A :=
  fun s io => match m s io with
              | TErr e io => h e s io
              | r => r
              end.
Definition get : TopM TopState := fun s io => TOk s s io.
Definition gets {A} (f : TopState -> A) : TopM A := fun s io => TOk (f s) s io.
Definition modify (f : TopState -> TopState) : TopM unit := fun s io => TOk tt (f s) io.
Definition get_env : TopM Env := gets s_env.
Definition get_scope : TopM Scope_ := fun s io => TOk (io_scope io) s io.
Definition set_scope (sc : Scope_) : TopM unit :=
  fun s io => TOk tt s {| io_scope := sc; io_out := io_out io |}.

Declare Scope top_scope.
Delimit Scope top_scope with top.
Notation "'let*' x := m 'in' k" := (bind m (fun x => k))
  (at level 200, x pattern, right associativity) : top_scope.
Notation "m ;; k" := (bind m (fun _ => k)) (at level 100, right associativity) : top_scope.
Local Open Scope top_scope.

Fixpoint mapM {A B} (f : A -> TopM B) (l : list A) : TopM (list B) :=
  match l with
  | [] => ret []
  | x :: l => let* y := f x in let* l' := mapM f l in ret (y :: l')
  end.

Fixpoint foldM {A B} (f : B -> A -> TopM B) (l : list A) (b : B) : TopM B :=
  match l with
  | [] => ret b
  | x :: l => let* b := f b x in foldM f l b
  end.

(** Print a line, except while the prelude is read. *)
Definition out (line : string) : TopM unit := fun s io =>
  TOk tt s (if s_quiet s then io
            else {| io_scope := io_scope io; io_out := line :: io_out io |}).

(** * Token reading *)

Definition get_toks : TopM (list Token) := gets (fun s => in_toks (s_input s)).
Definition set_toks (toks : list Token) : TopM unit :=
  modify (fun s => with_input s {| in_toks := toks; in_file := in_file (s_input s) |} (s_stack s)).

Definition cur_token : TopM (option Token) := let* toks := get_toks in ret (hd_error toks).
Definition peek_tok : TopM (option string) :=
  let* t := cur_token in ret (option_map t_text t).
Definition peek_is (t : string) : TopM bool :=
  let* o := peek_tok in
  ret (match o with Some t' => String.eqb t' t | None => false end).

Definition next_tok : TopM (option string) :=
  let* toks := get_toks in
  match toks with
  | t :: toks => set_toks toks ;; ret (Some (t_text t))
  | [] => ret None
  end.
Definition skip_tok : TopM unit := next_tok ;; ret tt.

Definition expect_tok (t : string) : TopM unit :=
  let* o := next_tok in
  match o with
  | Some t' => if String.eqb t' t then ret tt
               else throw ("expected '" ++ t ++ "' but found '" ++ t' ++ "'")
  | None => throw ("expected '" ++ t ++ "' but reached end of file")
  end.

Definition opens (brackets : bool) (t : string) : bool :=
  String.eqb t "(" || (brackets && String.eqb t "[").
Definition closes (brackets : bool) (t : string) : bool :=
  String.eqb t ")" || (brackets && String.eqb t "]").
Definition depth_after (brackets : bool) (t : string) (d : Z) : Z :=
  if opens brackets t then (d + 1)%Z else if closes brackets t then (d - 1)%Z else d.

(** Tokens up to a top-level [.], which is dropped. *)
Fixpoint split_dot (toks : list Token) (depth : Z) (acc : list string) : list string * list Token :=
  match toks with
  | [] => (rev acc, [])
  | t :: rest =>
      let x := t_text t in
      if String.eqb x "." && (depth =? 0)%Z then (rev acc, rest)
      else split_dot rest (depth_after false x depth) (x :: acc)
  end.
Definition read_until_dot : TopM (list string) :=
  let* toks := get_toks in
  let '(res, rest) := split_dot toks 0 [] in
  set_toks rest ;; ret res.

(** Tokens up to one of the stop tokens at depth 0, which is kept. *)
Fixpoint split_stop (stops : list string) (toks : list Token) (depth : Z) (acc : list string)
    : list string * list Token :=
  match toks with
  | [] => (rev acc, [])
  | t :: rest =>
      let x := t_text t in
      if (depth =? 0)%Z && str_mem x stops then (rev acc, toks)
      else split_stop stops rest (depth_after true x depth) (x :: acc)
  end.
Definition read_until (stops : list string) : TopM (list string) :=
  let* toks := get_toks in
  let '(res, rest) := split_stop stops toks 0 [] in
  set_toks rest ;; ret res.

(** Drop a parenthesized group. *)
Fixpoint skip_group (toks : list Token) (depth : Z) : list Token :=
  match toks with
  | [] => []
  | t :: rest =>
      let d := depth_after false (t_text t) depth in
      if String.eqb (t_text t) ")" && (d =? 0)%Z then rest else skip_group rest d
  end.

Fixpoint skip_line (line : nat) (toks : list Token) : list Token :=
  match toks with
  | t :: rest => if Nat.eqb (t_line t) line then skip_line line rest else toks
  | [] => []
  end.

Definition is_blank (c : ascii) : bool := Ascii.eqb c " " || Ascii.eqb c tab.

(** Skip a comment: a parenthesized group if one follows on the same line,
    otherwise the rest of the line.  Returns the comment text. *)
Definition skip_comment (comment : Token) : TopM string :=
  let* toks := get_toks in
  let group := match drop_while is_blank (t_after comment) with
               | c :: _ => Ascii.eqb c "("
               | [] => false
               end in
  set_toks (if group then skip_group toks 0 else skip_line (t_line comment) toks) ;;
  ret (rest_of_line comment).

(** Skip a Lisp s-expression (for [ev] and [bq] right sides). *)
Definition skip_sexp : TopM unit :=
  let* toks := get_toks in
  match toks with
  | t :: rest => set_toks (if String.eqb (t_text t) "(" then skip_group toks 0 else rest)
  | [] => ret tt
  end.

(** * Environment helpers *)

Definition get_module (name : string) : TopM (option Module_) :=
  gets (fun s => sm_get name (e_modules (s_env s))).
Definition add_module (name : string) (m : Module_) : TopM unit :=
  modify (fun s => with_env s (env_with_modules (s_env s) (SM.add name m (e_modules (s_env s))))).

Definition is_sort_of (env : Env) (name module : string) (s : SortId) : bool :=
  let i := env_sort env s in String.eqb (so_name i) name && String.eqb (so_module i) module.

(** Sorts may be qualified by a parameter or module name, as in [Elt.X]. *)
Definition find_sort_in (env : Env) (m : Module_) (name : string) : option SortId :=
  let named n := last_opt (filter (fun s => String.eqb (so_name (env_sort env s)) n) (m_sorts m)) in
  or_else (named name)
    match split_on "." name with
    | [n; q] => or_else (last_opt (filter (is_sort_of env n q) (m_sorts m))) (named n)
    | _ => if String.eqb name "Universal" then Some (e_universal env) else None
    end.

Definition find_sort (m : Module_) (name : string) : TopM (option SortId) :=
  let* sc := get_scope in
  let* env := get_env in
  ret (or_else (assoc_str name (sc_alias sc)) (find_sort_in env m name)).

Definition need_sort (m : Module_) (name : string) : TopM SortId :=
  let* o := find_sort m name in
  match o with
  | Some s => ret s
  | None => throw ("sort not defined: " ++ name)
  end.

(** A fresh sort. *)
Definition new_sort (name module : string) : TopM SortId :=
  fun s io =>
    let e := s_env s in
    let id := e_nsorts e in
    let universal := if String.eqb name "Universal" && String.eqb module "UNIVERSAL"
                     then id else e_universal e in
    TOk id (with_env s (env_with_sorts e
      (NM.add id {| so_name := name; so_module := module |} (e_sorts e)) (S id) universal
      (e_builtin_sorts e))) io.

Definition add_sort (m : Module_) (name : string) : TopM Module_ :=
  let* env := get_env in
  if existsb (is_sort_of env name (m_name m)) (m_sorts m) then ret m else
  let* id := new_sort name (m_name m) in
  ret (with_sorts m (m_sorts m ++ [id]) (m_subs m)).

(** A fresh operator. *)
Definition new_op (info : OpInfo) : TopM OpId :=
  fun s io =>
    let e := s_env s in
    let id := e_nops e in
    TOk id (with_env s (env_with_ops e (NM.add id info (e_ops e)) (S id))) io.

Definition set_op (o : OpId) (info : OpInfo) : TopM unit :=
  modify (fun s => let e := s_env s in
                   with_env s (env_with_ops e (NM.add o info (e_ops e)) (e_nops e))).

Definition retract_op (a b : SortId) : TopM OpId :=
  let* s := get in
  let row := opt_default (NM.empty _) (nm_get a (s_retracts s)) in
  match nm_get b row with
  | Some o => ret o
  | None =>
      let env := s_env s in
      let nm := ("r:" ++ so_name (env_sort env a) ++ ">" ++ so_name (env_sort env b))%string in
      let* o := new_op {|
        op_name := [nm]; op_key := nm; op_arity := [a]; op_coarity := b; op_module := "";
        op_prec := 0; op_form := [FTok nm; FTok "("; FArg max_prec a; FTok ")"];
        op_standard := true; op_assoc := false; op_comm := false; op_idem := false;
        op_id := None; op_idr := false; op_strat := None; op_memo := false; op_ite := false;
        op_retract := Some (a, b); op_alias := None |} in
      modify (fun s => with_tables s (s_templates s) (s_views s)
                         (NM.add a (NM.add b o row) (s_retracts s))) ;;
      ret o
  end.

(** * Terms *)

Definition add_vars (vars : SM.t SortId) (extra : list (string * SortId)) : SM.t SortId :=
  fold_left (fun m '(x, s) => SM.add x s m) extra vars.

(** Parse a token list as a term in module [m] with extra variables. *)
Definition parse_term (m : Module_) (toks : list string) (srt : option SortId)
    (extra : list (string * SortId)) : TopM (list PT) :=
  let* env := get_env in
  let p := {| p_ctx := mk_ctx env m; p_vars := add_vars (m_vars m) extra |} in
  ret (parse_all p toks (opt_default (e_universal env) srt)).

(** Coerce arguments to an operator's arity with retracts. *)
Fixpoint coerce_args (c : Ctx) (arity : list SortId) (args : list Term) : TopM (list Term) :=
  match args, arity with
  | a :: args, s :: arity =>
      let* a := if c_le c (term_sort a) s then ret a
                else let* r := retract_op (term_sort a) s in ret (TApp r [a] s false) in
      let* args := coerce_args c arity args in
      ret (a :: args)
  | _, _ => ret args
  end.

(** Convert a raw parse: insert retracts, flatten associative operators,
    and replace operators mapped by a view by their images. *)
Fixpoint convert (m : Module_) (t : Term) {struct t} : TopM Term :=
  match t with
  | TApp o l _ _ =>
      let* l := mapM (convert m) l in
      let* env := get_env in
      let info := env_op env o in
      let* l := coerce_args (mk_ctx env m) (op_arity info) l in
      let* env := get_env in
      ret (match op_alias info with
           | Some (vs, target) => subst_apply (mk_ctx env m) (combine vs l) target
           | None => mk_app (mk_ctx env m) o l
           end)
  | _ => ret t
  end.

(** * Rules *)

Definition mk_rule (lhs : Term) (rhs : Rhs) (cond : option Term) (label : option string)
    (kind : RuleKind) (origin : string) : Rule :=
  {| r_lhs := lhs; r_rhs := rhs; r_cond := cond; r_label := label; r_idcond := [];
     r_kind := kind; r_origin := origin; r_uid := 0 |}.

Definition with_uid (r : Rule) (uid : nat) : Rule :=
  {| r_lhs := r_lhs r; r_rhs := r_rhs r; r_cond := r_cond r; r_label := r_label r;
     r_idcond := r_idcond r; r_kind := r_kind r; r_origin := r_origin r; r_uid := uid |}.

(** Add a rule, numbering it if it is new. *)
Definition add_rule (m : Module_) (r : Rule) : TopM Module_ :=
  let* r := match r_uid r with
            | 0 => fun s io => TOk (with_uid r (s_next_uid s))
                                   (with_labels s (s_labels s) (S (s_next_uid s))) io
            | _ => ret r
            end in
  if existsb (fun q => Nat.eqb (r_uid q) (r_uid r)) (m_rules m) then ret m else
  let* env := get_env in
  let idx := match r_lhs r with
             | TApp o _ _ _ =>
                 sm_push (op_key (env_op env o)) (List.length (m_rules m), r) (m_rule_idx m)
             | _ => m_rule_idx m
             end in
  ret (with_rules m (m_rules m ++ [r]) idx).

(** Tokens that no operator, variable or constant of the module knows. *)
Definition unknown_tokens (env : Env) (m : Module_) (toks : list string) : list string :=
  let known := fold_left (fun k o =>
    fold_left (fun k f => match f with FTok t => SM.add t tt k | FArg _ _ => k end)
              (op_form (env_op env o)) k) (m_ops m) (SM.empty _) in
  dedup String.eqb (filter (fun t =>
    negb (SM.mem t known || str_mem t ["("; ")"; ","; "."] || starts_with "." t ||
          SM.mem t (m_vars m) || negb (is_nil (builtin_consts (mk_ctx env m) t)))) toks).

Definition newline_str : string := String newline EmptyString.

Definition no_parse (m : Module_) (what : string) (toks : list string) : TopM unit :=
  let* env := get_env in
  let hint := match unknown_tokens env m toks with
              | [] => ""
              | [t] => newline_str ++ "unknown symbol: " ++ t
              | ts => newline_str ++ "unknown symbols: " ++ join " " ts
              end%string in
  out ("Error: no parse for " ++ what ++ ": " ++ tok_str toks ++ hint).

(** Parse the two sides of an equation, choosing a compatible pair
    ([parser$find_rule_pair]). *)
Definition parse_equation (m : Module_) (lhsT rhsT : list string) (condT : option (list string))
    : TopM (option (Term * Term * option Term)) :=
  let* env := get_env in
  let c := mk_ctx env m in
  let* lhss := parse_term m lhsT None [] in
  match lhss with
  | [] => no_parse m "the left side of this equation" lhsT ;; ret None
  | l0 :: _ =>
  let* rhss := parse_term m rhsT None [] in
  match rhss with
  | [] => no_parse m "the right side of this equation" rhsT ;; ret None
  | r0 :: _ =>
  let sort_of t := term_sort (pt_term t) in
  let pairs := list_prod lhss rhss in
  let best '(l, r) := negb (pt_ill l) && c_le c (sort_of r) (sort_of l) && negb (pt_ill r) in
  let good '(l, r) := negb (pt_ill l) && same_comp c (sort_of r) (sort_of l) in
  let '(l, r) := opt_default (l0, r0) (or_else (find best pairs) (find good pairs)) in
  let* lhs := convert m (pt_term l) in
  let* rhs := convert m (pt_term r) in
  let ls := term_sort lhs in
  let rs := term_sort rhs in
  let* rhs := if negb (c_le c rs ls) && same_comp c rs ls
              then let* ro := retract_op rs ls in ret (TApp ro [rhs] ls false)
              else ret rhs in
  match condT with
  | None => ret (Some (lhs, rhs, None))
  | Some ct =>
      let* cs := parse_term m ct (find_sort_in env m "Bool") [] in
      match cs with
      | [] => no_parse m "the condition" ct ;; ret None
      | cd :: _ => let* cd := convert m (pt_term cd) in ret (Some (lhs, rhs, Some cd))
      end
  end
  end
  end.

(** * Operator declarations *)

Record Attrs := {
  a_assoc : bool; a_comm : bool; a_idem : bool;
  a_id : option (list string); a_idr : bool;
  a_prec : option nat; a_gather : option (list string); a_strat : option (list nat);
  a_memo : bool; a_poly : bool
}.

Definition no_attrs : Attrs := {|
  a_assoc := false; a_comm := false; a_idem := false; a_id := None; a_idr := false;
  a_prec := None; a_gather := None; a_strat := None; a_memo := false; a_poly := false |}.

Definition a_flags (a : Attrs) assoc comm idem memo poly : Attrs := {|
  a_assoc := a_assoc a || assoc; a_comm := a_comm a || comm; a_idem := a_idem a || idem;
  a_id := a_id a; a_idr := a_idr a; a_prec := a_prec a; a_gather := a_gather a;
  a_strat := a_strat a; a_memo := a_memo a || memo; a_poly := a_poly a || poly |}.
Definition a_set_id (a : Attrs) id idr : Attrs := {|
  a_assoc := a_assoc a; a_comm := a_comm a; a_idem := a_idem a; a_id := id; a_idr := idr;
  a_prec := a_prec a; a_gather := a_gather a; a_strat := a_strat a; a_memo := a_memo a;
  a_poly := a_poly a |}.
Definition a_set_syntax (a : Attrs) prec gather strat : Attrs := {|
  a_assoc := a_assoc a; a_comm := a_comm a; a_idem := a_idem a; a_id := a_id a;
  a_idr := a_idr a; a_prec := prec; a_gather := gather; a_strat := strat;
  a_memo := a_memo a; a_poly := a_poly a |}.

(** A strategy; negative entries (lazy arguments) do nothing here. *)
Definition strat_of (toks : list string) : list nat :=
  filter_map (fun t => match parse_Z t with
                       | Some z => if (z <? 0)%Z then None else Some (Z.to_nat z)
                       | None => None
                       end) toks.

(** The rest of a parenthesized group whose [(] has been read. *)
Definition read_group : TopM (list string) :=
  let* g := read_until [")"] in skip_tok ;; ret g.

(** Attributes up to the closing bracket; every round reads a token, so
    the number of tokens left is enough fuel. *)
Fixpoint read_attrs_go (fuel : nat) (a : Attrs) : TopM Attrs :=
  match fuel with
  | 0 => ret a
  | S fuel =>
      let* o := next_tok in
      match o with
      | None => ret a
      | Some t =>
          let is_tok := str_mem t in
          let go := read_attrs_go fuel in
          if is_tok ["]"] then ret a
          else if is_tok ["assoc"; "associative"] then go (a_flags a true false false false false)
          else if is_tok ["comm"; "commutative"] then go (a_flags a false true false false false)
          else if is_tok ["idem"; "idempotent"] then go (a_flags a false false true false false)
          else if is_tok ["memo"] then go (a_flags a false false false true false)
          else if is_tok ["ctor"; "constr"; "intrinsic"] then go a
          else if is_tok ["id:"; "identity:"; "idr:"; "identity-rules:"] then
            let* x := next_tok in
            let* item := match x with
                         | Some x => if String.eqb x "(" then read_group else ret [x]
                         | None => ret []
                         end in
            go (a_set_id a (Some item) (is_tok ["idr:"; "identity-rules:"]))
          else if is_tok ["prec"; "precedence"] then
            let* n := next_tok in
            go (match n with
                | Some n => a_set_syntax a (option_map N.to_nat (parse_N n)) (a_gather a) (a_strat a)
                | None => a
                end)
          else if is_tok ["gather"; "gathering"] then
            expect_tok "(" ;;
            let* g := read_group in go (a_set_syntax a (a_prec a) (Some g) (a_strat a))
          else if is_tok ["strat"; "strategy"] then
            expect_tok "(" ;;
            let* g := read_group in go (a_set_syntax a (a_prec a) (a_gather a) (Some (strat_of g)))
          else if is_tok ["("] then
            let* g := read_group in go (a_set_syntax a (a_prec a) (a_gather a) (Some (strat_of g)))
          else if is_tok ["poly"; "polymorphic"] then
            skip_tok ;;   (* the Lisp resolver name *)
            go (a_flags a false false false false true)
          else match parse_Z t with
               | Some z => go (a_set_syntax a (Some (Z.to_nat z)) (a_gather a) (a_strat a))
               | None => go a
               end
      end
  end.
Definition read_attrs : TopM Attrs :=
  expect_tok "[" ;;
  let* toks := get_toks in read_attrs_go (S (List.length toks)) no_attrs.

(** The attribute list if there is one. *)
Definition read_opt_attrs : TopM Attrs :=
  let* b := peek_is "[" in if b then read_attrs else ret no_attrs.

(** Split the names of an [ops] declaration: single tokens or parenthesized
    groups.  [grp] is the group being read, with its depth. *)
Fixpoint split_op_names (toks : list string) (grp : option (nat * list string)) : list (list string) :=
  match toks, grp with
  | [], None => []
  | [], Some (_, g) => [rev g]
  | t :: toks, None =>
      if String.eqb t "(" then split_op_names toks (Some (0, []))
      else [t] :: split_op_names toks None
  | t :: toks, Some (d, g) =>
      if String.eqb t "(" then split_op_names toks (Some (S d, t :: g))
      else if String.eqb t ")" then
        match d with
        | 0 => rev g :: split_op_names toks None
        | S d => split_op_names toks (Some (d, t :: g))
        end
      else split_op_names toks (Some (d, t :: g))
  end.

(** Remove parentheses if they enclose everything. *)
Definition strip_parens (toks : list string) : list string :=
  match toks with
  | p :: ((_ :: _) as rest) =>
      if String.eqb p "(" && match last_opt rest with Some q => String.eqb q ")" | None => false end
      then
        let inner := removelast rest in
        let '(d, ok) := fold_left (fun '(d, ok) t =>
          let d := depth_after false t d in (d, ok && (0 <=? d)%Z)) inner (0%Z, true) in
        if ok && (d =? 0)%Z then inner else toks
      else toks
  | _ => toks
  end.

Definition op_with_id (i : OpInfo) (id : option Term) (idr : bool) : OpInfo := {|
  op_name := op_name i; op_key := op_key i; op_arity := op_arity i; op_coarity := op_coarity i;
  op_module := op_module i; op_prec := op_prec i; op_form := op_form i;
  op_standard := op_standard i; op_assoc := op_assoc i; op_comm := op_comm i;
  op_idem := op_idem i; op_id := id; op_idr := idr; op_strat := op_strat i;
  op_memo := op_memo i; op_ite := op_ite i; op_retract := op_retract i; op_alias := op_alias i |}.

Definition op_with_attrs (i : OpInfo) assoc comm idem : OpInfo := {|
  op_name := op_name i; op_key := op_key i; op_arity := op_arity i; op_coarity := op_coarity i;
  op_module := op_module i; op_prec := op_prec i; op_form := op_form i;
  op_standard := op_standard i; op_assoc := assoc; op_comm := comm; op_idem := idem;
  op_id := op_id i; op_idr := op_idr i; op_strat := op_strat i;
  op_memo := op_memo i; op_ite := op_ite i; op_retract := op_retract i; op_alias := op_alias i |}.

(** The same operator under another name, rank and form. *)
Definition op_with_rank (i : OpInfo) name arity coarity prec form standard : OpInfo := {|
  op_name := name; op_key := join " " name; op_arity := arity; op_coarity := coarity;
  op_module := op_module i; op_prec := prec; op_form := form; op_standard := standard;
  op_assoc := op_assoc i; op_comm := op_comm i; op_idem := op_idem i; op_id := op_id i;
  op_idr := op_idr i; op_strat := op_strat i; op_memo := op_memo i; op_ite := op_ite i;
  op_retract := op_retract i; op_alias := op_alias i |}.

(** A theory operator standing for a term over the actual module. *)
Definition op_as_alias (i : OpInfo) module alias : OpInfo := {|
  op_name := op_name i; op_key := op_key i; op_arity := op_arity i; op_coarity := op_coarity i;
  op_module := module; op_prec := op_prec i; op_form := op_form i;
  op_standard := op_standard i; op_assoc := false; op_comm := false; op_idem := op_idem i;
  op_id := None; op_idr := op_idr i; op_strat := op_strat i; op_memo := op_memo i;
  op_ite := op_ite i; op_retract := op_retract i; op_alias := Some alias |}.

Definition declare_op (m : Module_) (name : list string) (arity : list SortId) (coarity : SortId)
    (a : Attrs) : TopM Module_ :=
  let* env := get_env in
  let key := join " " name in
  (* same declaration already present? *)
  if existsb (fun o => let i := env_op env o in
                       String.eqb (op_key i) key && nats_eqb (op_arity i) arity &&
                       Nat.eqb (op_coarity i) coarity) (m_ops m) then ret m else
  let '(prec, form, standard) := compute_form name arity (a_assoc a) (a_prec a) (a_gather a) in
  let info := {|
    op_name := name; op_key := key; op_arity := arity; op_coarity := coarity;
    op_module := m_name m; op_prec := prec; op_form := form; op_standard := standard;
    op_assoc := a_assoc a; op_comm := a_comm a; op_idem := a_idem a; op_id := None;
    op_idr := a_idr a; op_strat := a_strat a; op_memo := a_memo a;
    op_ite := a_poly a && strs_eqb name ["if"; "_"; "then"; "_"; "else"; "_"; "fi"];
    op_retract := None; op_alias := None |} in
  let* o := new_op info in
  let m := with_ops m (m_ops m ++ [o]) in
  match a_id a with
  | None => ret m
  | Some idt =>
      let* env := get_env in
      let m' := refresh env m in
      let* ps := parse_term m' idt None [] in
      let c := mk_ctx env m' in
      match find (fun pt => existsb (c_le c (term_sort (pt_term pt))) arity) ps with
      | Some pt =>
          let* t := convert m' (pt_term pt) in
          set_op o (op_with_id info (Some t) (a_idr a)) ;; ret m
      | None => out ("Error: no parse for identity for operator " ++ key) ;; ret m
      end
  end.

(** * Identity and idempotence rules, identity completion *)

Definition add_theory_rules (m : Module_) (o : OpId) : TopM Module_ :=
  let* env := get_env in
  let info := env_op env o in
  let c := mk_ctx env m in
  let co := op_coarity info in
  let theory k := kind_eqb k KIdent || kind_eqb k KIdem in
  let is_for r := match head_op (r_lhs r) with Some o' => Nat.eqb o' o | None => false end in
  (* finalizing a module twice (an open module) must not repeat rules *)
  if existsb (fun r => theory (r_kind r) && is_for r) (m_rules m) then ret m else
  match op_arity info with
  | [s1; s2] =>
      let add m l v kind := add_rule m (mk_rule (TApp o l co false) (RTerm v) None None kind (m_name m)) in
      let* m := if op_idem info
                then let v := TVar "U_idem" s1 in add m [v; v] v KIdem
                else ret m in
      match op_id info with
      | None => ret m
      | Some id =>
          let left := c_le c (term_sort id) s1 in
          let* m := if left then let v := TVar "X_id" s2 in add m [id; v] v KIdent else ret m in
          if negb (left && op_comm info) && c_le c (term_sort id) s2
          then let v := TVar "Y_id" s1 in add m [v; id] v KIdent
          else ret m
      end
  | _ => ret m
  end.

(** Simplify identities away: [op(id, t) = t]
    ([term$normalize_for_identity]). *)
Fixpoint drop_identities (c : Ctx) (t : Term) : Term :=
  match t with
  | TApp o l _ _ =>
      let l := map (drop_identities c) l in
      let info := c_op c o in
      match op_id info, op_arity info with
      | Some id, [_; _] =>
          let keep := filter (fun a => negb (eqv a id)) l in
          if Nat.eqb (List.length keep) (List.length l) then mk_app c o l else
          match keep with
          | [] => id
          | [a] => a
          | _ => mk_app c o keep
          end
      | _, _ => mk_app c o l
      end
  | _ => t
  end.

(** Does [p] match some non-variable subterm of [t]? *)
Fixpoint occurs_as_subterm (c : Ctx) (p t : Term) {struct t} : bool :=
  match t with
  | TApp _ l _ _ => is_some (first_match c p t) || existsb (occurs_as_subterm c p) l
  | _ => false
  end.

(** Candidate variables for identity completion: variables that are
    arguments of an operator with an [id:] identity whose sort admits it. *)
Fixpoint id_candidates (c : Ctx) (t : Term) (acc : list (string * Term)) {struct t}
    : list (string * Term) :=
  match t with
  | TApp o l _ _ =>
      let info := c_op c o in
      let acc := match op_id info, op_arity info with
        | Some id, [_; _] =>
            if op_idr info then acc else
            fold_left (fun acc a =>
              match a with
              | TVar x s =>
                  if c_le c (term_sort id) s && is_none (assoc_str x acc) then acc ++ [(x, id)] else acc
              | _ => acc
              end) l acc
        | _, _ => acc
        end in
      fold_left (fun acc a => id_candidates c a acc) l acc
  | _ => acc
  end.

(** The non-empty subsets of a list, in the order of their bit masks (the
    first element being the lowest bit). *)
Definition subsets {A} (l : list A) : list (list A) :=
  tl (fold_right (fun x subs => flat_map (fun s => [s; x :: s]) subs) [[]] l).

(** Identity completion of a rule ([mod_eval$$add_identity_completions],
    simplified): instantiate subsets of identity-candidate variables with
    the identity, keep the useful instances and forbid the bad ones. *)
Definition id_completions (c : Ctx) (r : Rule) : list Rule * Rule :=
  if negb (kind_eqb (r_kind r) KPlain) then ([], r) else
  let cands := id_candidates c (r_lhs r) [] in
  if is_nil cands || (4 <? List.length cands) then ([], r) else
  let '(good, bad) := fold_left (fun '(good, bad) sub =>
    let inst t := drop_identities c (subst_apply c sub t) in
    let lhs := inst (r_lhs r) in
    let cond := option_map inst (r_cond r) in
    let rhs := match r_rhs r with RTerm t => RTerm (inst t) | b => b end in
    let is_bad :=
      is_var lhs ||
      match rhs with
      | RTerm t => (is_none (r_cond r) && occurs_as_subterm c lhs t) || eqv lhs t
      | RBuiltin _ => false
      end ||
      match cond with Some cd => occurs_as_subterm c lhs cd | None => false end in
    if is_bad then (good, sub :: bad)
    (* subsumed by the original rule, or by another instance? *)
    else if is_some (first_match c (r_lhs r) lhs) ||
            existsb (fun g => is_some (first_match c (r_lhs g) lhs)) good then (good, bad)
    else (good ++ [{| r_lhs := lhs; r_rhs := rhs; r_cond := cond;
                      r_label := option_map (fun l => l ++ "-compl")%string (r_label r);
                      r_idcond := r_idcond r; r_kind := KCompl; r_origin := r_origin r;
                      r_uid := 0 |}], bad)) (subsets cands) ([], []) in
  (good, {| r_lhs := r_lhs r; r_rhs := r_rhs r; r_cond := r_cond r; r_label := r_label r;
            r_idcond := bad; r_kind := r_kind r; r_origin := r_origin r; r_uid := r_uid r |}).

(** * Module construction *)

Definition new_module (name kind : string) : TopM Module_ :=
  modify (fun s => with_labels s (s_labels s) (S (s_next_uid s))) ;;
  ret (empty_module name kind).

(** Add the elements of [l'] that are not in [l] yet. *)
Definition add_new {A} (eqb : A -> A -> bool) (l l' : list A) : list A :=
  l ++ rev (fold_left (fun acc x => if existsb (eqb x) l || existsb (eqb x) acc then acc
                                    else x :: acc) l' []).
Definition add_new_ids (l l' : list nat) : list nat :=
  let seen := fold_left (fun m x => NM.add x tt m) l (NM.empty _) in
  l ++ rev (snd (fold_left (fun '(m, acc) x =>
    if NM.mem x m then (m, acc) else (NM.add x tt m, x :: acc)) l' (seen, []))).

Definition imports_module (m : Module_) (name : string) : bool :=
  existsb (fun '(_, n) => String.eqb n name) (m_imports m).

(** Import module [imp] into [m] (contents are shared; rules copied). *)
Definition import_into (m imp : Module_) (mode : string) : TopM Module_ :=
  let key := m_name imp in
  if imports_module m key then ret m else
  let imports := m_imports m ++ [(mode, key)] ++
                 filter (fun '(_, n) => negb (imports_module m n)) (m_imports imp) in
  let pair_eqb '(a, b) '(a', b') := Nat.eqb a a' && Nat.eqb b b' in
  let m1 := with_sorts m (add_new_ids (m_sorts m) (m_sorts imp))
                         (add_new pair_eqb (m_subs m) (m_subs imp)) in
  let m1 := with_ops m1 (add_new_ids (m_ops m) (m_ops imp)) in
  let* m1 := foldM add_rule (m_rules imp) m1 in
  let principal :=
    if is_none (m_principal m) && negb (String.eqb key "BOOL") &&
       str_mem mode ["protecting"; "pr"; "extending"; "ex"; "including"; "inc"]
    then m_principal imp else m_principal m in
  ret (with_header m1 (m_name m) imports
         (add_new String.eqb (m_builtins m) (m_builtins imp)) principal).

(** Import BOOL unless the module already has the sort Bool
    ([mod_eval$$include_BOOL]). *)
Definition ensure_bool (m : Module_) : TopM Module_ :=
  let* s := get in
  if negb (s_include_bool s) || existsb (is_sort_of (s_env s) "Bool" "TRUTH-VALUE") (m_sorts m)
  then ret m else
  match sm_get "BOOL" (e_modules (s_env s)) with
  | Some b =>
      let* m := import_into m b "protecting" in
      let* env := get_env in ret (refresh env m)
  | None => ret m
  end.

(** Overloaded operators below an operator with equational attributes
    inherit them ([mod_eval$$propagate_attributes]). *)
Definition propagate_attrs (m : Module_) : TopM Module_ :=
  let* env := get_env in
  let m := refresh env m in
  let c := mk_ctx env m in
  let inherit info cur o2 :=
    let i2 := env_op env o2 in
    if c_le c (op_coarity info) (op_coarity i2) && le_all c (op_arity info) (op_arity i2) &&
       (op_assoc i2 || op_comm i2 || op_idem i2 || is_some (op_id i2)) then
      let cur := op_with_attrs cur (op_assoc cur || op_assoc i2) (op_comm cur || op_comm i2)
                                   (op_idem cur || op_idem i2) in
      match op_id cur with
      | None => op_with_id cur (op_id i2) (op_idr i2)
      | Some _ => cur
      end
    else cur in
  let ops := fold_left (fun ops o =>
    let info := env_op env o in
    if is_some (op_alias info) || is_some (op_retract info) ||
       negb (Nat.eqb (List.length (op_arity info)) 2) then ops else
    match filter (fun o2 => negb (Nat.eqb o2 o)) (overloads c o) with
    | [] => ops
    | others => NM.add o (fold_left (inherit info) others info) ops
    end) (m_ops m) (e_ops env) in
  let env := env_with_ops env ops (e_nops env) in
  modify (fun s => with_env s env) ;;
  ret (refresh env m).

Definition finalize_module (m : Module_) : TopM Module_ :=
  let* m := propagate_attrs m in
  let* env := get_env in
  let own o := String.eqb (op_module (env_op env o)) (m_name m) in
  let* m := foldM (fun m o => if own o then add_theory_rules m o else ret m) (m_ops m) m in
  let c := mk_ctx env m in
  let rules := m_rules m in
  let* m := foldM (fun m2 r =>
    if negb (String.eqb (r_origin r) (m_name m)) then add_rule m2 r else
    let '(extra, r) := id_completions c r in
    let* m2 := add_rule m2 r in
    foldM (fun m2 e =>
      if existsb (fun q => eqv (r_lhs q) (r_lhs e) && kind_eqb (r_kind q) (r_kind e)) rules
      then ret m2 else add_rule m2 e) extra m2) rules (with_rules m [] (SM.empty _)) in
  ret (refresh env m).
