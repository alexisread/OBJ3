(** The whole interpreter running inside Rocq, without extraction: a
    transcript is a value one can state theorems about. *)

From Stdlib Require Import List String Ascii.
From Obj3 Require Import Util Front.Top Front.Commands.
Import ListNotations.
Open Scope string_scope.

Definition no_files : ReadFile := fun _ _ => inl "no files here".

Fixpoint loop (fuel : nat) (s : TopState) (io : IOState) : list string :=
  match fuel with
  | 0 => ["out of fuel"]
  | S fuel =>
      if finished s then fst (take_output io) else
      match run_command no_files s io with
      | TOk _ s io => loop fuel s io
      | TErr e _ => [e]
      end
  end.

(** The lines printed for a program, without a prelude. *)
Definition transcript (program : string) : list string :=
  let start := after_prelude (init_top (SM.empty _) 1000) false true in
  match start_file (fun _ _ => inr ("program", list_ascii_of_string program)) "" start init_io with
  | TOk _ s io => filter (fun l => negb (String.eqb l rule_line)) (loop 100 s io)
  | TErr e _ => [e]
  end.

Example peano : transcript "
  obj PEANO is
    sort N .
    op 0 : -> N .
    op s_ : N -> N [prec 1] .
    op _+_ : N N -> N [assoc comm prec 3] .
    vars X Y : N .
    eq X + 0 = X .
    eq X + (s Y) = s (X + Y) .
  endo
  reduce s 0 + s s 0 ." =
  ["obj PEANO";
   "reduce in PEANO : s 0 + s (s 0)";
   "rewrites: 2";
   "result N: s (s (s 0))";
   "certificate: checked (2 steps, 0 conditions, 0 trusted built-in equations)"].
Proof. vm_compute; reflexivity. Qed.
