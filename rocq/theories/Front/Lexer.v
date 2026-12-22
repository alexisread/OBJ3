(** OBJ3 lexical analysis ([top/reader.lsp]).

    Tokens are separated by white space; the characters [( ) , [ ] { } _]
    are always tokens on their own.  Each token keeps its line and the text
    that follows it, so the top level can implement end-of-line comments
    and echo [***>] comments. *)

From Stdlib Require Import List String Ascii Bool Arith NArith.
From Obj3 Require Import Util.
Import ListNotations.
Local Open Scope char_scope.
Local Open Scope list_scope.

Record Token := { t_text : string; t_line : nat; t_after : list ascii }.

Definition char_mem (c : ascii) (l : list ascii) : bool := existsb (Ascii.eqb c) l.

Definition newline : ascii := "010".
Definition tab : ascii := "009".

Definition is_single_char (c : ascii) : bool :=
  char_mem c ["("; ")"; ","; "["; "]"; "{"; "}"; "_"].
Definition is_space_char (c : ascii) : bool :=
  char_mem c [" "; tab; newline; "013"; "012"].

(** [word] is the token being read and [acc] the tokens so far, both in
    reverse; [cs] is the text still to read. *)
Fixpoint tokenize_go (cs : list ascii) (line : nat) (word : list ascii) (acc : list Token)
    : list Token :=
  let flush := match word with
               | [] => acc
               | _ => {| t_text := string_of_list_ascii (rev word); t_line := line; t_after := cs |} :: acc
               end in
  match cs with
  | [] => rev' flush
  | c :: cs' =>
      if is_space_char c then
        tokenize_go cs' (if Ascii.eqb c newline then S line else line) [] flush
      else if is_single_char c then
        tokenize_go cs' line []
          ({| t_text := String c EmptyString; t_line := line; t_after := cs' |} :: flush)
      else tokenize_go cs' line (c :: word) acc
  end.

Definition tokenize (src : list ascii) : list Token := tokenize_go src 1 [] [].

Definition tokenize_str (s : string) : list string :=
  map t_text (tokenize (list_ascii_of_string s)).

Fixpoint drop_while (p : ascii -> bool) (l : list ascii) : list ascii :=
  match l with
  | c :: l' => if p c then drop_while p l' else l
  | [] => []
  end.

(** Characters up to the end of the line, in reverse. *)
Fixpoint line_rev (cs acc : list ascii) : list ascii :=
  match cs with
  | [] => acc
  | c :: cs => if Ascii.eqb c newline then acc else line_rev cs (c :: acc)
  end.

(** Text from the end of a token to the end of its line. *)
Definition rest_of_line (t : Token) : string :=
  string_of_list_ascii (rev (line_rev (t_after t) [])).

(** The same without white space at either end. *)
Definition rest_of_line_trimmed (t : Token) : string :=
  string_of_list_ascii
    (drop_while is_space_char (rev (drop_while is_space_char (line_rev (t_after t) [])))).
