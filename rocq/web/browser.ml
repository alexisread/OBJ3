(* One synchronous command per worker call. Strings cross as UTF-8. *)
open Obj3_core
open Host
type js
external text : string -> js = "caml_jsstring_of_string"
external string : js -> string = "caml_string_of_jsstring"
external wrap : (js -> js) -> js = "caml_js_wrap_callback"
external global : string -> js = "caml_js_expr"
external set : js -> js -> js -> unit = "caml_js_set"

let files = Hashtbl.create 80
let chars s = List.init (String.length s) (String.get s)
let path dir name =
  let parts = String.split_on_char '/' (dir ^ "/" ^ name) in
  let push acc = function
    | "" | "." -> acc
    | ".." -> (match acc with [] -> [] | _ :: xs -> xs)
    | x -> x :: acc in
  String.concat "/" (List.rev (List.fold_left push [] parts))

let read from name =
  let p = path (Filename.dirname from) name in
  let key = Filename.remove_extension p in
  match Hashtbl.find_opt files key with
  | Some src -> Inr (key, chars src)
  | None -> Inl ("File unavailable: " ^ p)

let ok = function TOk ((),s,io) -> s,io | TErr (e,_) -> failwith e
let base = ref (init_top (table_map float_functions) max_int,init_io)
let current = ref !base
let load name src (s,io) =
  ok (start_file (fun _ _ -> Inr (name,chars src)) name s io)

let init src =
  let rec loop (s,io) =
    if finished s then base := after_prelude s true true, snd (take_output io)
    else loop (ok (run_command read s io)) in
  loop (load "prelude" src !base)

let size = ref 0
let next () =
  let s,io = !current in
  let rec execute s io =
    let s,io = ok (run_command read s io) in
    match s.s_stack,s.s_pending with
    | _::_::_,_ | _,Some _ -> execute s io
    | _ -> s,io in
  match s.s_input.in_toks with
  | [] -> ""
  | t::_ ->
    let start = !size - List.length t.t_after - String.length t.t_text in
    let s,io = execute s io in
    let lines,io = take_output io in
    current := s,io;
    let stop = match s.s_input.in_toks with
      | [] -> !size
      | u::_ -> !size - List.length u.t_after - String.length u.t_text in
    Printf.sprintf "%d\n%d\n%s\n%s" start stop t.t_text (String.concat "\n" lines)

let dispatch req =
  let body = String.sub req 1 (String.length req - 1) in
  let pair () =
    let i = String.index body '\n' in
    String.sub body 0 i, String.sub body (i+1) (String.length body-i-1) in
  match req.[0] with
  | 'I' -> init body; ""
  | 'F' -> let n,v = pair () in Hashtbl.replace files n v; ""
  | 'R' -> let n,v = pair () in size := String.length v;
           Hashtbl.replace files n v; current := load n v !base; ""
  | 'S' -> next ()
  | _ -> failwith "Unknown browser command"

let () = set (global "globalThis") (text "obj3")
  (wrap (fun x -> text (try dispatch (string x) with e -> "!" ^ Printexc.to_string e)))
