/-
  Entry points for the browser build: the page hands over the prelude,
  the library files and the document, then asks for one command at a time.

  Commands are re-run only from the first one that changed: the state
  after every command is kept, which costs little because `TopState` is
  immutable.
-/
import Obj3.Front.Commands

namespace Obj3.Web

structure Snap where
  stop : Nat
  state : TopState
  json : String
  deriving Inhabited

structure S where
  base : TopState := {}
  cur : TopState := {}
  src : String := ""
  snaps : Array Snap := #[]
  /-- index of the next snapshot to hand out -/
  next : Nat := 0
  done : Bool := false
  deriving Inhabited

initialize webRef : IO.Ref S ← IO.mkRef {}

def runIn (st : TopState) (act : TopM α) : IO (α × TopState) := do
  scopeRef.set {}
  act.run st

@[export obj3_init]
def init (prelude : String) : IO Unit := do
  let st : TopState := { quiet := true }
  let (_, st) ← runIn { st with input := { src := prelude, toks := tokenize prelude, file := "prelude" } } runInput
  let st := { st with includeBool := true, cur := none, quiet := false, web := true, input := default }
  webRef.set { base := st, cur := st }

@[export obj3_add_file]
def addFile (name content : String) : IO Unit :=
  webRef.modify fun s =>
    let b := { s.base with vfs := s.base.vfs.insert name content }
    { s with base := b, cur := b, snaps := #[], next := 0, src := "" }

def commonPrefix (a b : ByteArray) : Nat := Id.run do
  let n := min a.size b.size
  let mut i := 0
  while i < n && a.get! i == b.get! i do i := i + 1
  return i

/-- Load a document; returns how many leading commands are still valid. -/
@[export obj3_set_source]
def setSource (name src : String) : IO UInt32 := do
  let s ← webRef.get
  let toks := tokenize src
  let cp := commonPrefix s.src.toUTF8 src.toUTF8
  let same := s.src == src
  let keep := (s.snaps.takeWhile (fun sn => same || sn.stop < cp))
  let st := match keep.back? with
    | some sn => sn.state
    | none => s.base
  let stop := (keep.back?.map (·.stop)).getD 0
  let pos := if keep.isEmpty then 0 else
    (toks.findIdx? (fun t => t.startPos.byteIdx ≥ stop)).getD toks.size
  webRef.set { s with cur := { st with input := { src, toks, pos, file := name } },
                      src, snaps := keep, next := 0, done := false }
  return keep.size.toUInt32

/-- Result of the next command as JSON, or the empty string at the end. -/
@[export obj3_step]
def stepJson : IO String := do
  let s ← webRef.get
  if h : s.next < s.snaps.size then
    webRef.set { s with next := s.next + 1 }
    return s.snaps[s.next].json
  if s.done then return ""
  let st0 := { s.cur with events := #[] }
  let some tok := st0.input.toks[st0.input.pos]? | return ""
  let (more, st) ← runIn st0 step
  let stop := if st.input.pos == 0 then 0 else
    ((st.input.toks[st.input.pos - 1]?).map (·.stopPos.byteIdx)).getD 0
  let json := (J.o [("start", .n tok.startPos.byteIdx), ("stop", .n stop), ("cmd", .s tok.text),
                    ("events", .a (st.events.toList.map Event.toJ))]).render
  let st := { st with events := #[] }
  webRef.set { s with cur := st, snaps := s.snaps.push { stop, state := st, json },
                      next := s.next + 1, done := !more }
  return json

end Obj3.Web
