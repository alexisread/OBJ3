(** Double-precision floats as specification floats: reading, printing and
    arithmetic.  Everything is computed in Rocq except the transcendental
    functions, which the program running the interpreter passes in. *)

From Stdlib Require Import List String Ascii Bool Arith NArith ZArith SpecFloat.
From Obj3 Require Import Util.
Import ListNotations.
Local Open Scope string_scope.
Local Open Scope Z_scope.

Definition prec53 : Z := 53.
Definition emax1024 : Z := 1024.

Definition fadd := SFadd prec53 emax1024.
Definition fsub := SFsub prec53 emax1024.
Definition fmul := SFmul prec53 emax1024.
Definition fdiv := SFdiv prec53 emax1024.
Definition fsqrt := SFsqrt prec53 emax1024.

(** Nearest float to [m * 2^e]. *)
Definition float_of (m e : Z) : spec_float := binary_normalize prec53 emax1024 m e false.

Record FloatExt := {
  fx_exp : spec_float -> spec_float;
  fx_log : spec_float -> spec_float;
  fx_sin : spec_float -> spec_float;
  fx_cos : spec_float -> spec_float;
  fx_atan : spec_float -> spec_float
}.

(** The float written [whole.frac], both numeric. *)
Definition float_of_decimal (neg : bool) (whole frac : string) : option spec_float :=
  match parse_N whole, parse_N frac with
  | Some a, Some b =>
      let ten := Z.pow 10 (Z.of_nat (String.length frac)) in
      let v := fadd (float_of (Z.of_N a) 0) (fdiv (float_of (Z.of_N b) 0) (float_of ten 0)) in
      Some (if neg then SFopp v else v)
  | _, _ => None
  end.

(** [n / d] rounded to the nearest integer, ties to even. *)
Definition div_round (n d : Z) : Z :=
  let '(q, r) := Z.div_eucl n d in
  match 2 * r ?= d with
  | Lt => q
  | Gt => q + 1
  | Eq => if Z.even q then q else q + 1
  end.

(** Pad with zeros on the left. *)
Definition pad_left (width : nat) (s : string) : string :=
  string_of_list_ascii (repeat "0"%char (width - String.length s)) ++ s.

Fixpoint drop_zeros (l : list ascii) : list ascii :=
  match l with
  | "0"%char :: l' => drop_zeros l'
  | _ => l
  end.

(** Six decimals as C's [%f], then trailing zeros dropped, keeping one
    after the point. *)
Definition show_float (f : spec_float) : string :=
  match f with
  | S754_nan => "NaN"
  | S754_infinity s => if s then "-inf" else "inf"
  | S754_zero s => if s then "-0.0" else "0.0"
  | S754_finite s m e =>
      let million := 1000000 in
      let v := match e with
               | Zneg p => div_round (Zpos m * million) (Z.pow 2 (Zpos p))
               | _ => Zpos m * million * Z.pow 2 e
               end in
      let '(whole, frac) := Z.div_eucl v million in
      let digits := rev (drop_zeros (rev (list_ascii_of_string (pad_left 6 (show_Z frac))))) in
      (if s then "-" else "") ++ show_Z whole ++ "." ++
        match digits with [] => "0" | _ => string_of_list_ascii digits end
  end.
