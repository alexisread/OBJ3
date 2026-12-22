(** Extraction of the interpreter to OCaml.

    The directives below are trusted.  Beyond the standard library's
    (booleans, lists, strings as OCaml strings, [N]/[Z] as Zarith integers):

    - [nat] becomes [int].  In the interpreter [nat] is only used for ids,
      positions, line numbers, precedences and fuel; the numbers of OBJ
      programs are [N] and [Z].
    - [phys_eq] becomes pointer equality, which is only a shortcut in front
      of reflexive tests (see [Core/Basic.v]). *)

From Stdlib Require Import List String Ascii Bool Arith NArith ZArith.
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNativeString.
From Stdlib Require Import ExtrOcamlNatInt ExtrOcamlZBigInt.
From Obj3 Require Import Util Core.Basic Front.Builtins Front.Top Front.Commands.

Extract Inlined Constant phys_eq => "(==)".

(* nat as int.  The type annotations matter for speed: without them OCaml
   uses its polymorphic comparison. *)
Extract Inlined Constant Nat.add => "(+)".
Extract Constant Nat.eqb => "(fun (n : int) m -> n = m)".
Extract Constant Nat.leb => "(fun (n : int) m -> n <= m)".
Extract Constant Nat.ltb => "(fun (n : int) m -> n < m)".
Extract Constant Nat.compare =>
  "(fun (n : int) m -> if n = m then Eq else if n < m then Lt else Gt)".
Extract Inlined Constant List.length => "List.length".
Extract Constant N.of_nat => "Big_int_Z.big_int_of_int".
Extract Constant N.to_nat => "Big_int_Z.int_of_big_int".
Extract Constant Z.of_nat => "Big_int_Z.big_int_of_int".
Extract Constant Z.to_nat => "(fun z -> Stdlib.max 0 (Big_int_Z.int_of_big_int z))".

(* integers *)
Extract Constant N.eqb => "Big_int_Z.eq_big_int".
Extract Constant N.leb => "Big_int_Z.le_big_int".
Extract Constant N.ltb => "Big_int_Z.lt_big_int".
Extract Constant Z.leb => "Big_int_Z.le_big_int".
Extract Constant Z.ltb => "Big_int_Z.lt_big_int".
Extract Constant N.gcd => "Big_int_Z.gcd_big_int".
Extract Constant Z.gcd => "Big_int_Z.gcd_big_int".

(* characters and strings *)
Extract Constant String.eqb => "(fun (a : string) b -> a = b)".
Extract Constant Ascii.eqb => "(fun (a : char) b -> a = b)".
Extract Constant N_of_ascii => "(fun c -> Big_int_Z.big_int_of_int (Char.code c))".
Extract Inlined Constant String.length => "String.length".
Extract Constant String.compare =>
  "(fun a b -> let r = Stdlib.compare (a : string) b in
    if r = 0 then Eq else if r < 0 then Lt else Gt)".
Extract Constant String.get => "(fun n s -> if n < String.length s then Some s.[n] else None)".
Extract Constant String.substring =>
  "(fun n m s -> let l = String.length s in
    if n >= l then """" else String.sub s n (Stdlib.min m (l - n)))".

Set Extraction Output Directory ".".
Extraction "obj3_core.ml" init_top init_io after_prelude table_map start_file run_command
  finished take_output.
