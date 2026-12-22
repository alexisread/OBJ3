module Big = Z (* Zarith; the extracted code has a module Z of its own *)
open Obj3_core

(* Floats cross the boundary as mantissa and exponent. *)
let to_float = function
  | S754_zero s -> if s then -0. else 0.
  | S754_infinity s -> if s then neg_infinity else infinity
  | S754_nan -> nan
  | S754_finite (s, m, e) ->
      let x = ldexp (Big.to_float m) (Big.to_int e) in
      if s then -.x else x

let of_float x =
  let s = Float.sign_bit x in
  match classify_float x with
  | FP_nan -> S754_nan
  | FP_infinite -> S754_infinity s
  | FP_zero -> S754_zero s
  | FP_normal | FP_subnormal ->
      let m, e = frexp (Float.abs x) in
      (* subnormal numbers have fewer mantissa bits *)
      let bits = min 53 (e + 1074) in
      S754_finite (s, Big.of_float (ldexp m bits), Big.of_int (e - bits))

let on_floats f x = of_float (f (to_float x))

let float_functions =
  { fx_exp = on_floats exp; fx_log = on_floats log; fx_sin = on_floats sin;
    fx_cos = on_floats cos; fx_atan = on_floats atan }
