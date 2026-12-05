/- Executable examples for the standalone cell scaffold (System/Cell/SPEC.md S11). -/
import Linen.System.Cell.Project

open System.Cell.Project

namespace LinenTest.System.Cell.Project

private def revision := "0123456789abcdef0123456789abcdef01234567"

private def plan (existing : String → Option String) : Except String (Array File) := do
  let cfg ← Config.check "leanprover/lean4:v4.36.0" revision
  (scaffold (m := Id) cfg existing).run

#guard (Config.check "leanprover/lean4:v4.36.0" "main").isOk == false
#guard (Config.check "unstable\nstable" revision).isOk == false
#guard (plan (fun _ => none)).toOption.map (·.map (·.path)) ==
  some #["lakefile.toml", "lean-toolchain", "lake-manifest.json", "Main.lean", ".gitignore"]
#guard (plan (fun _ => none)).toOption.bind (fun files =>
  (files.find? (·.path == "lake-manifest.json")).bind fun file =>
    (Lean.Json.parse file.content >>= (·.getObjValAs? (Array Lean.Json) "packages")).toOption.bind fun packages =>
      packages[0]?.bind fun package =>
        ((·, ·) <$> package.getObjValAs? String "rev" <*> package.getObjValAs? String "inputRev").toOption) == some (revision, revision)
#guard (plan (fun path => if path == ".gitignore" then some "notes/" else none)).toOption.bind
    (fun files => files.find? (·.path == ".gitignore") |>.map (·.content)) == some "notes/\n.lake/\n"
#guard (plan (fun path => if path == "Main.lean" then some "existing source" else none)).isOk == false
#guard (plan (fun path => if path == "lakefile.lean" then some "existing config" else none)).isOk == false
#guard ((plan fun _ => none).bind (fun files =>
  plan (fun path => (files.find? (·.path == path)).map (·.content)))).toOption.map (·.size) == some 0
#guard (Sources.files {contract := "contract", implementation := "implementation"}).map (·.path) ==
  #["Cell/Contract.lean", "Cell/Implementation.lean"]

end LinenTest.System.Cell.Project
