(** The OBJ3 mixfix term parser, following [parser/parser.lsp] (Megrelis
    and Winkler): a precedence-driven, all-parses mixfix parser over the
    operator table of the current module.

    - [get_term] reads an initial term: a variable, a built-in constant, a
      parenthesized term (with optional qualification [(t).S]), or an
      "antefix" operator (one whose form starts with a token).
    - [continuing] extends a term to the right with "latefix" operators
      (form [_ tok ...]) or juxtaposition operators (form [_ _ ...]).
    - Every alternative is kept; the caller picks the complete parses,
      preferring well-defined ones.

    Precedences run from 0 to 127; an operator may be used where the level
    constraint is at least its precedence. *)

From Stdlib Require Import List String Ascii Bool Arith NArith ZArith.
From Obj3 Require Import Util Core.Basic Front.Float Front.Print.
Import ListNotations.
Local Open Scope string_scope.
Local Open Scope list_scope.
Local Open Scope nat_scope.

(** A parsed term, with the "ill-defined" mark (some argument sort is not
    below the operator's arity, so a retract is needed). *)
Record PT := { pt_term : Term; pt_ill : bool }.

(** One partial parse: term, its precedence level, and the unread tokens. *)
Record Part := { pa_pt : PT; pa_level : nat; pa_rest : list string }.

Record PCtx := {
  p_ctx : Ctx;
  p_vars : SM.t SortId           (* module variables plus extra ones *)
}.

Inductive Syntactic := Juxt | Latefix | Antefix.

Definition syntactic_type (info : OpInfo) : Syntactic :=
  match op_name info with
  | a :: rest =>
      if String.eqb a "_" then
        match rest with
        | b :: _ => if String.eqb b "_" then Juxt else Latefix
        | [] => Latefix
        end
      else Antefix
  | [] => Antefix
  end.

(** Built-in constants for a token, in the sorts available in the module. *)
Definition builtin_consts (c : Ctx) (tok : string) : list Term :=
  let has n := str_mem n (m_builtins (c_mod c)) in
  let srt n := opt_default 0 (sm_get n (e_builtin_sorts (c_env c))) in
  let neg := starts_with "-" tok in
  let body := if neg then str_drop 1 tok else tok in
  let alpha_at n := match String.get n tok with Some ch => is_alpha ch | None => false end in
  let integer :=
    match parse_N tok with
    | Some n =>
        if N.eqb n 0 then if has "Zero" then [TLit (LNat 0) (srt "Zero")] else []
        else if has "NzNat" then [TLit (LNat n) (srt "NzNat")] else []
    | None =>
        match (if neg then parse_N body else None) with
        | Some n => if has "NzInt" && negb (N.eqb n 0)
                    then [TLit (LInt (- Z.of_N n)) (srt "NzInt")] else []
        | None => []
        end
    end in
  let ratio :=
    if has "NzRat" then
      match split_on "/" body with
      | [a; b] =>
          match parse_N a, parse_N b with
          | Some a, Some b =>
              if N.eqb a 0 || N.eqb b 0 then [] else
              let g := N.gcd a b in
              let den := (b / g)%N in
              let num := let n := Z.of_N (a / g) in if neg then Z.opp n else n in
              if N.eqb den 1 then
                [if neg then TLit (LInt num) (srt "NzInt") else TLit (LNat (a / g)) (srt "NzNat")]
              else [TLit (LRat num den) (srt "NzRat")]
          | _, _ => []
          end
      | _ => []
      end
    else [] in
  let id := if has "Id" && alpha_at 0 then [TLit (LStr tok) (srt "Id")] else [] in
  let qid := if has "QId" && starts_with "'" tok && alpha_at 1
             then [TLit (LStr tok) (srt "QId")] else [] in
  let float :=
    if has "Float" then
      match split_on "." body with
      | [a; b] => match float_of_decimal neg a b with
                  | Some f => [TLit (LFloat f) (srt "Float")]
                  | None => []
                  end
      | _ => []
      end
    else [] in
  integer ++ ratio ++ id ++ qid ++ float.

Section Parser.
  Variable p : PCtx.
  Let c := p_ctx p.

  Definition lookup_ops (tok : string) : list OpId :=
    opt_default [] (sm_get tok (m_parse_dict (c_mod c))).

  Definition pt_sort (t : PT) : SortId := term_sort (pt_term t).

  Definition compatible (s srt : SortId) : bool :=
    Nat.eqb srt (e_universal (c_env c)) || c_le c s srt || c_le c srt s || same_comp c s srt.

  (** Can [t0] be the first argument of [o]? *)
  Definition check_operator (t0 : PT) (level0 : nat) (o : OpId) : bool :=
    match op_form (c_op c o) with
    | FArg prec srt :: _ =>
        let s := pt_sort t0 in
        (level0 <=? prec) && (c_le c s srt || c_le c srt s || same_comp c s srt)
    | _ => false
    end.

  Definition juxt_ops (t0 : PT) (level0 level : nat) : list OpId :=
    filter (fun o => (op_prec (c_op c o) <=? level) && check_operator t0 level0 o)
           (m_juxt (c_mod c)).

  (** Terms for operator [o] with collected arguments. *)
  Definition make_terms (o : OpId) (accs : list (list PT * list string)) : list Part :=
    let info := c_op c o in
    let arity := op_arity info in
    map (fun '(args, rest) =>
      let sorts := map pt_sort args in
      let terms := map pt_term args in
      let pt :=
        if (List.length arity <=? List.length sorts) && le_all c sorts arity then
          let o' := lowest_op c o sorts in
          {| pt_term := TApp o' terms (poly_sort c (c_op c o') terms) false;
             pt_ill := existsb pt_ill args |}
        else {| pt_term := TApp o terms (op_coarity info) false; pt_ill := true |} in
      {| pa_pt := pt; pa_level := op_prec info; pa_rest := rest |}) accs.

  Definition find_sort_name (n : string) : option SortId :=
    find (fun s => String.eqb (sort_name c s) n) (m_sorts (c_mod c)).

  (** A sort qualification [.S] (or [. S]) after a parenthesized term. *)
  Definition qualification (toks : list string) : option (SortId * list string) :=
    match toks with
    | t :: rest =>
        if starts_with "." t && (1 <? String.length t) then
          option_map (fun s => (s, rest)) (find_sort_name (str_drop 1 t))
        else if String.eqb t "." then
          match rest with
          | s :: rest => option_map (fun s => (s, rest)) (find_sort_name s)
          | [] => None
          end
        else None
    | [] => None
    end.

  (** Operators that can continue the partial parse [e] at token [tok]. *)
  Definition choose_ops (e : Part) (tok : string) (level : nat) : list OpId :=
    let juxt := juxt_ops (pa_pt e) (pa_level e) level in
    if String.eqb tok "(" then juxt
    else if String.eqb tok ")" || String.eqb tok "," then []
    else
      let from_ops := flat_map (fun o =>
        let info := c_op c o in
        if op_prec info <=? level then
          match syntactic_type info with
          | Antefix => juxt
          | Latefix => if check_operator (pa_pt e) (pa_level e) o then [o] else []
          | Juxt => []
          end
        else []) (lookup_ops tok) in
      let var_like := SM.mem tok (p_vars p) || negb (is_nil (builtin_consts c tok)) in
      dedup Nat.eqb (if var_like then from_ops ++ juxt else from_ops).

  Section Step.
    Variable parse : list string -> nat -> SortId -> list Part.

    (** Extend argument lists along the rest of an operator's form. *)
    Fixpoint collect_args (accs : list (list PT * list string)) (form : list FormItem)
        : list (list PT * list string) :=
      match form with
      | [] => accs
      | item :: form =>
          let accs' := match item with
            | FTok s => filter_map (fun '(args, toks) =>
                match toks with
                | t :: rest => if String.eqb t s then Some (args, rest) else None
                | [] => None
                end) accs
            | FArg prec srt => flat_map (fun '(args, toks) =>
                map (fun part => (args ++ [pa_pt part], pa_rest part)) (parse toks prec srt)) accs
            end in
          match accs' with [] => [] | _ => collect_args accs' form end
      end.

    Definition get_parenthesized (toks : list string) : list Part :=
      flat_map (fun part =>
        match pa_rest part with
        | t :: rest =>
            if String.eqb t ")" then
              match qualification rest with
              | Some (srt, next) =>
                  if c_le c (pt_sort (pa_pt part)) srt
                  then [{| pa_pt := pa_pt part; pa_level := 0; pa_rest := next |}] else []
              | None => [{| pa_pt := pa_pt part; pa_level := 0; pa_rest := rest |}]
              end
            else []
        | [] => []
        end) (parse toks max_prec (e_universal (c_env c))).

    Definition get_term (toks : list string) (level : nat) : list Part :=
      match toks with
      | [] => []
      | tok :: rest =>
          if String.eqb tok "(" then get_parenthesized rest
          else if String.eqb tok ")" || String.eqb tok "," then []
          else
            let leaf t := {| pa_pt := {| pt_term := t; pt_ill := false |};
                             pa_level := 0; pa_rest := rest |} in
            match sm_get tok (p_vars p) with
            | Some s => [leaf (TVar tok s)]
            | None => []
            end ++
            map leaf (builtin_consts c tok) ++
            flat_map (fun o =>
              let info := c_op c o in
              match syntactic_type info with
              | Antefix =>
                  if op_prec info <=? level
                  then make_terms o (collect_args [([], rest)] (tl (op_form info))) else []
              | _ => []
              end) (lookup_ops tok)
      end.
  End Step.

  (** [parse_go fuel] is the pair of [parse], which reads a term from the
      start of a token list, and [continuing], which extends partial
      parses.  A nested [parse] or [continuing] starts at a later token,
      except that extending a term parses its next argument from where the
      term ends, so two units of fuel per token are enough. *)
  Fixpoint parse_go (fuel : nat)
      : (list string -> nat -> SortId -> list Part) * (list Part -> nat -> SortId -> list Part) :=
    match fuel with
    | 0 => (fun _ _ _ => [], fun _ _ _ => [])
    | S fuel =>
        let '(parse, continuing) := parse_go fuel in
        (fun toks level srt =>
           match toks with
           | [] => []
           | _ => continuing (get_term parse toks level) level srt
           end,
         fun parts level srt =>
           flat_map (fun e =>
             (if compatible (pt_sort (pa_pt e)) srt then [e] else []) ++
             match pa_rest e with
             | [] => []
             | tok :: _ =>
                 flat_map (fun o =>
                   match make_terms o (collect_args parse [([pa_pt e], pa_rest e)]
                                         (tl (op_form (c_op c o)))) with
                   | [] => []
                   | res => continuing res level srt
                   end) (choose_ops e tok level)
             end) parts)
    end.

  (** Parse a token list to all complete parses (well-defined ones if there
      are any). *)
  Definition parse_all (toks : list string) (srt : SortId) : list PT :=
    let parts := fst (parse_go (4 * (List.length toks + 2))) toks max_prec srt in
    let complete := map pa_pt (filter (fun e => is_nil (pa_rest e)) parts) in
    match filter (fun t => negb (pt_ill t)) complete with
    | [] => complete
    | well => well
    end.
End Parser.
