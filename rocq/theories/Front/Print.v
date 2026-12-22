(** Term printing, following [term$print2] in [basic/term_print.lsp]:
    mixfix with parentheses where the context precedence is not above the
    operator's precedence, and spaces between tokens as the Lisp code
    decides them.  Line wrapping is not reproduced. *)

From Stdlib Require Import List String Ascii Bool Arith NArith.
From Obj3 Require Import Util Core.Basic Front.Lexer Front.Float.
Import ListNotations.
Local Open Scope string_scope.
Local Open Scope list_scope.
Local Open Scope nat_scope.

Definition max_prec : nat := 127.

(** Characters with reader syntax ([reader$get_syntax] non-nil). *)
Definition is_syntax_char (c : ascii) : bool :=
  is_single_char c || char_mem c [" "%char; tab; newline; "013"%char].

Definition need_space_right (tok : string) : bool :=
  match str_last tok with Some c => negb (is_syntax_char c) | None => true end.
Definition need_space_left (tok : string) : bool :=
  match str_first tok with Some c => negb (is_syntax_char c) | None => true end.
Definition need_space (t1 t2 : string) : bool := need_space_right t1 && need_space_left t2.
Definition need_space_bars (t1 t2 : string) : bool :=
  (String.eqb t1 "_" && (String.eqb t2 "_" || need_space_left t2)) ||
  (String.eqb t2 "_" && need_space_right t1) ||
  need_space t1 t2.

Definition show_lit (l : Lit) : string :=
  match l with
  | LNat n => show_N n
  | LInt i => show_Z i
  | LRat n d => show_Z n ++ "/" ++ show_N d
  | LFloat f => show_float f
  | LStr s => s
  end.

(** Name of an operator in prefix syntax. *)
Fixpoint join_std (prev : option string) (nm : list string) : string :=
  match nm with
  | [] => ""
  | tok :: nm =>
      (match prev with
       | Some p => if need_space p tok then " " else ""
       | None => ""
       end) ++ tok ++ join_std (Some tok) nm
  end.

(** Fill the form of an operator.  Each argument is a function from the
    precedence of its place to its text. *)
Fixpoint print_items (form : list FormItem) (args : list (nat -> string)) (prev : option string)
    : string :=
  let space next := match prev with
                    | Some p => if need_space_bars p next then " " else ""
                    | None => ""
                    end in
  match form with
  | [] => ""
  | FTok tk :: form => space tk ++ tk ++ print_items form args (Some tk)
  | FArg p _ :: form =>
      match args with
      | a :: args => space "_" ++ a p ++ print_items form args (Some "_")
      | [] => space "_" ++ print_items form [] (Some "_")
      end
  end.

Definition print_form (info : OpInfo) (args : list (nat -> string)) (prec : nat) : string :=
  let s := print_items (op_form info) args None in
  if prec <=? op_prec info then "(" ++ s ++ ")" else s.

(** An argument that is itself headed by the associative operator needs no
    parentheses. *)
Definition print_arg (same : bool) (pr : nat -> string) : nat -> string :=
  fun p => pr (if same then max_prec else p).

(** More than two arguments of an associative operator are printed as a
    right-associated binary term. *)
Fixpoint print_bin (info : OpInfo) (args : list (bool * (nat -> string))) (prec : nat) : string :=
  match args with
  | [] => ""
  | (same, pr) :: rest =>
      print_form info
        [print_arg (op_assoc info && same) pr;
         fun p => match rest with
                  | [(same, pr)] => print_arg same pr p
                  | _ => print_bin info rest max_prec
                  end] prec
  end.

Fixpoint print_prec (c : Ctx) (t : Term) (prec : nat) {struct t} : string :=
  match t with
  | TVar x _ => x
  | TLit l _ => show_lit l
  | TApp o l _ _ =>
      let info := c_op c o in
      let args := map (fun a =>
        (match a with TApp o' _ _ _ => same_op c o o' | _ => false end, print_prec c a)) l in
      if is_some (op_retract info) then
        (* retracts are not shown *)
        match args with (_, pr) :: _ => pr max_prec | [] => "" end
      else if op_standard info then
        let nm := join_std None (op_name info) in
        if is_nil l then nm
        else nm ++ "(" ++ join "," (map (fun '(_, pr) => pr max_prec) args) ++ ")"
      else
        match l, op_name info with
        | [], [tok] =>
            if String.eqb tok "_" then print_form info [] prec else tok
        | _, _ =>
            if op_assoc info && (2 <? List.length l) then print_bin info args prec
            else print_form info
                   (map (fun '(same, pr) => print_arg (op_assoc info && same) pr) args) prec
        end
  end.

Definition print_term (c : Ctx) (t : Term) : string := print_prec c t max_prec.
