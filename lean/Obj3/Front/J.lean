/-
  A tiny JSON writer for the web front end.  (`Lean.Json` would pull the
  whole compiler library into the WebAssembly binary.)
-/
namespace Obj3

inductive J where
  | s (v : String)
  | n (v : Nat)
  | b (v : Bool)
  | a (v : List J)
  | o (v : List (String × J))
  | null
  deriving Inhabited

namespace J

def hex (n : Nat) : Char := if n < 10 then Char.ofNat (48 + n) else Char.ofNat (87 + n)

def esc (s : String) : String :=
  s.foldl (fun acc c =>
    if c == '"' then acc ++ "\\\"" else if c == '\\' then acc ++ "\\\\"
    else if c == '\n' then acc ++ "\\n" else if c == '\r' then acc ++ "\\r"
    else if c == '\t' then acc ++ "\\t"
    else if c.toNat < 32 then
      (((acc ++ "\\u00").push (hex (c.toNat / 16))).push (hex (c.toNat % 16)))
    else acc.push c) ""

partial def render : J → String
  | s v => "\"" ++ esc v ++ "\""
  | n v => toString v
  | b v => if v then "true" else "false"
  | null => "null"
  | a vs => "[" ++ ",".intercalate (vs.map render) ++ "]"
  | o kvs => "{" ++ ",".intercalate (kvs.map fun (k, v) => "\"" ++ esc k ++ "\":" ++ render v) ++ "}"

end J

/-- Something the web front end shows: a kind, the byte range of the
    command or module item it belongs to, and its data. -/
structure Event where
  kind : String
  start : Nat
  stop : Nat
  data : List (String × J)
  deriving Inhabited

def Event.toJ (e : Event) : J :=
  .o ([("kind", .s e.kind), ("start", .n e.start), ("stop", .n e.stop)] ++ e.data)

end Obj3
