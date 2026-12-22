(* Command line program for the extracted interpreter.

   Everything about OBJ3 is in the extracted module [Obj3_core]; this file
   parses the arguments, reads files, prints the output after each command
   and supplies the transcendental functions on floats. *)

module Big = Z (* Zarith; the extracted code has a module Z of its own *)
open Obj3_core

let default_prelude = "../source/obj3/prelude/obj3sp.obj"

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

(* A file is looked for relative to the including file, as written, then
   with the extension .obj. *)
let read_file including path =
  let p0 =
    if Filename.is_relative path then Filename.concat (Filename.dirname including) path else path in
  let candidates = [ p0; Filename.remove_extension p0 ^ ".obj"; p0 ^ ".obj" ] in
  match List.find_opt Sys.file_exists candidates with
  | None ->
      Inl ("no such file or directory (error code: 2)\n  file: " ^ p0 ^ ".obj")
  | Some p -> (
      try
        let ic = open_in_bin p in
        let text = really_input_string ic (in_channel_length ic) in
        close_in ic;
        Inr (p, List.init (String.length text) (String.get text))
      with Sys_error e | Failure e -> Inl e)

let fatal msg =
  prerr_endline ("obj3: " ^ msg);
  exit 1

let print_output io =
  let lines, io = take_output io in
  if lines <> [] then begin
    List.iter print_endline lines;
    flush stdout
  end;
  io

let rec run_commands st io =
  let io = print_output io in
  if finished st then (st, io)
  else
    match run_command read_file st io with
    | TOk ((), st, io) -> run_commands st io
    | TErr (e, _) -> fatal e
    | exception Stack_overflow ->
        fatal "stack overflow (conditions of rules nested too deeply)"

let run_file (st, io) path =
  match start_file read_file path st io with
  | TOk ((), st, io) -> run_commands st io
  | TErr (e, _) -> fatal e

let usage = "usage: obj3 [--prelude PATH] [--trace] [--cert] FILE.obj ..."

let () =
  let prelude = ref default_prelude and trace = ref false and cert = ref false in
  let files = ref [] in
  Arg.parse
    [ ("--prelude", Arg.Set_string prelude, "PATH  the prelude to load");
      ("--trace", Arg.Set trace, "  print every rewrite step");
      ("--cert", Arg.Set cert, "  certify each reduction and check the certificate") ]
    (fun f -> files := f :: !files) usage;
  let st, io = run_file (init_top (table_map float_functions) max_int, init_io) !prelude in
  let st = after_prelude st !trace !cert in
  print_endline "OBJ> ";
  ignore (List.fold_left run_file (st, io) (List.rev !files))
