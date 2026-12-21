import Obj3.Web
open Obj3.Web
def main (args : List String) : IO UInt32 := do
  init (← IO.FS.readFile args[0]!)
  for f in args.drop 2 do addFile ((f.dropRight 4).replace "../source/examples/" "") (← IO.FS.readFile f)
  let src ← IO.FS.readFile args[1]!
  let mut n ← setSource "main" src
  repeat
    let j ← stepJson
    if j.isEmpty then break
    IO.println j
  n ← setSource "main" (src ++ " \n")
  IO.eprintln s!"reused {n}"
  return 0
