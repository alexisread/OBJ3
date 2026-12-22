(** Small helpers shared by the whole port: finite maps, strings, lists. *)

From Stdlib Require Import List String Ascii Bool Arith NArith ZArith.
From Stdlib Require Import FMapAVL OrderedTypeEx.
From Stdlib Require Import DecimalString.
Import ListNotations.
Local Open Scope string_scope.
Local Open Scope list_scope.
Local Open Scope nat_scope.

(** * Finite maps

    [SM] maps strings and [NM] maps numbers (sort and operator ids).  They
    replace the Lean port's hash tables; nothing depends on the order in
    which either enumerates its keys. *)

Module SM := FMapAVL.Make String_as_OT.
Module NM := FMapAVL.Make Nat_as_OT.

Definition sm_get {A} (k : string) (m : SM.t A) : option A := SM.find k m.
Definition nm_get {A} (k : nat) (m : NM.t A) : option A := NM.find k m.

Definition opt_default {A} (d : A) (o : option A) : A :=
  match o with Some x => x | None => d end.

Definition is_some {A} (o : option A) : bool :=
  match o with Some _ => true | None => false end.
Definition is_none {A} (o : option A) : bool := negb (is_some o).

Definition or_else {A} (o o' : option A) : option A :=
  match o with Some _ => o | None => o' end.

(** Append to the list stored under a key. *)
Definition sm_push {A} (k : string) (x : A) (m : SM.t (list A)) : SM.t (list A) :=
  SM.add k (opt_default [] (sm_get k m) ++ [x]) m.

(** * Lists *)

Definition is_nil {A} (l : list A) : bool :=
  match l with [] => true | _ => false end.

Definition nat_mem (x : nat) (l : list nat) : bool := existsb (Nat.eqb x) l.
Definition str_mem (x : string) (l : list string) : bool := existsb (String.eqb x) l.

Fixpoint list_eqb {A} (eqb : A -> A -> bool) (l l' : list A) : bool :=
  match l, l' with
  | [], [] => true
  | x :: l, y :: l' => eqb x y && list_eqb eqb l l'
  | _, _ => false
  end.

Definition strs_eqb : list string -> list string -> bool := list_eqb String.eqb.
Definition nats_eqb : list nat -> list nat -> bool := list_eqb Nat.eqb.

(** Pointwise test on the common prefix, both lists having the same length
    where it matters. *)
Fixpoint all2 {A B} (p : A -> B -> bool) (l : list A) (l' : list B) : bool :=
  match l, l' with
  | x :: l, y :: l' => p x y && all2 p l l'
  | _, _ => true
  end.

(** Remove the first element that satisfies [p]. *)
Fixpoint remove_first {A} (p : A -> bool) (l : list A) : option (list A) :=
  match l with
  | [] => None
  | x :: l =>
      if p x then Some l
      else match remove_first p l with
           | Some l' => Some (x :: l')
           | None => None
           end
  end.

Fixpoint set_nth {A} (n : nat) (x : A) (l : list A) : list A :=
  match n, l with
  | _, [] => []
  | 0, _ :: l => x :: l
  | S n, y :: l => y :: set_nth n x l
  end.

(** Remove duplicates, keeping first occurrences. *)
Definition dedup {A} (eqb : A -> A -> bool) (l : list A) : list A :=
  rev (fold_left (fun acc x => if existsb (eqb x) acc then acc else x :: acc) l []).

Fixpoint filter_map {A B} (f : A -> option B) (l : list A) : list B :=
  match l with
  | [] => []
  | x :: l => match f x with
              | Some y => y :: filter_map f l
              | None => filter_map f l
              end
  end.

(** Position of the first element that satisfies [p]. *)
Fixpoint find_index {A} (p : A -> bool) (l : list A) : option nat :=
  match l with
  | [] => None
  | x :: l => if p x then Some 0 else option_map S (find_index p l)
  end.

(** Elements from position [a] up to, not including, [b]. *)
Definition slice {A} (a b : nat) (l : list A) : list A := firstn (b - a) (skipn a l).

Fixpoint last_opt {A} (l : list A) : option A :=
  match l with
  | [] => None
  | [x] => Some x
  | _ :: l => last_opt l
  end.

(** * Stable merge sort *)

Section Sort.
  Context {A : Type} (le : A -> A -> bool).

  Fixpoint merge (l1 : list A) : list A -> list A :=
    match l1 with
    | [] => fun l2 => l2
    | x :: l1' =>
        fix merge_aux (l2 : list A) : list A :=
          match l2 with
          | [] => l1
          | y :: l2' => if le x y then x :: merge l1' l2 else y :: merge_aux l2'
          end
    end.

  (** The stack holds sorted runs, a run at depth [n] having [2^n]
      elements; later elements are nearer the top, which keeps the sort
      stable. *)
  Fixpoint push_run (run : list A) (stack : list (option (list A))) : list (option (list A)) :=
    match stack with
    | [] => [Some run]
    | None :: stack => Some run :: stack
    | Some r :: stack => None :: push_run (merge r run) stack
    end.

  Fixpoint flatten_runs (acc : list A) (stack : list (option (list A))) : list A :=
    match stack with
    | [] => acc
    | None :: stack => flatten_runs acc stack
    | Some r :: stack => flatten_runs (merge r acc) stack
    end.

  Definition msort (l : list A) : list A :=
    flatten_runs [] (fold_left (fun st x => push_run [x] st) l []).
End Sort.

(** * Strings *)

Definition starts_with (p s : string) : bool := String.prefix p s.

Definition str_drop (n : nat) (s : string) : string :=
  String.substring n (String.length s - n) s.

Definition join (sep : string) (l : list string) : string := String.concat sep l.

(** Token lists are shown separated by single spaces. *)
Definition tok_str (toks : list string) : string := join " " toks.

Definition str_first (s : string) : option ascii := String.get 0 s.
Definition str_last (s : string) : option ascii := String.get (String.length s - 1) s.

Definition is_digit (c : ascii) : bool :=
  let n := N_of_ascii c in (48 <=? n)%N && (n <=? 57)%N.

Definition is_alpha (c : ascii) : bool :=
  let n := N_of_ascii c in
  ((65 <=? n)%N && (n <=? 90)%N) || ((97 <=? n)%N && (n <=? 122)%N).

(** Is the string a non-empty sequence of decimal digits? *)
Definition is_numeric (s : string) : bool :=
  negb (String.length s =? 0) && forallb is_digit (list_ascii_of_string s).

Definition digits_value (l : list ascii) : N :=
  fold_left (fun n c => n * 10 + (N_of_ascii c - 48))%N l 0%N.

(** The number written by a numeric string. *)
Definition parse_N (s : string) : option N :=
  if is_numeric s then Some (digits_value (list_ascii_of_string s)) else None.

Definition parse_Z (s : string) : option Z :=
  if starts_with "-" s then option_map (fun n => Z.opp (Z.of_N n)) (parse_N (str_drop 1 s))
  else option_map Z.of_N (parse_N s).

Definition show_N (n : N) : string := NilZero.string_of_uint (N.to_uint n).
Definition show_Z (z : Z) : string := NilZero.string_of_int (Z.to_int z).
Definition show_nat (n : nat) : string := show_N (N.of_nat n).

(** Split at every occurrence of a character (always at least one part). *)
Definition split_on (c : ascii) (s : string) : list string :=
  let step x '(cur, parts) :=
    if Ascii.eqb x c then ([], string_of_list_ascii cur :: parts) else (x :: cur, parts) in
  let '(cur, parts) := fold_right step ([], []) (list_ascii_of_string s) in
  string_of_list_ascii cur :: parts.
