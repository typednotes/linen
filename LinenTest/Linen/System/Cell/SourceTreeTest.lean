import Linen.System.Cell.SourceTree

namespace Tests.System.Cell.SourceTree

open Lean (Json toJson)
open _root_.System.Cell (SourceTree)

private def bundle (files : List (String × String)) : ByteArray :=
  let index := files.toArray.map fun (name, data) =>
    Json.mkObj [("path", toJson name), ("size", toJson data.utf8ByteSize)]
  let header := (Json.mkObj [("version", toJson (1 : Nat)), ("files", .arr index)]).compress.toUTF8
  let length := header.size
  ByteArray.mk #[length.toUInt8, (length >>> 8).toUInt8, 0, 0] ++ header ++
    (String.join (files.map Prod.snd)).toUTF8

private def project := [("lakefile.toml", "name = \"demo\"\n"), ("lean-toolchain", "leanprover/lean4:v4.36.0\n")]

-- S18: The snapshot round-trips exactly, including nested files.
#guard let bytes := bundle (("Cell/Main.lean", "def main := 42\n") :: project)
  (SourceTree.decode bytes).toOption.map SourceTree.encode == some bytes

-- S18: Reject path escape, duplicate paths, path conflicts, and trailing data.
#guard (SourceTree.decode (bundle (("../outside", "") :: project))).toOption.isNone
#guard (SourceTree.decode (bundle (("/absolute", "") :: project))).toOption.isNone
#guard (SourceTree.decode (bundle (("Cell\\Main.lean", "") :: project))).toOption.isNone
#guard (SourceTree.decode (bundle (("Cell", "") :: ("Cell/Main.lean", "") :: project))).toOption.isNone
#guard (SourceTree.decode (bundle (("Cell", "") :: ("Cell", "") :: project))).toOption.isNone
#guard (SourceTree.decode (bundle project ++ "extra".toUTF8)).toOption.isNone
#guard (SourceTree.decode (bundle [])).toOption.isNone

end Tests.System.Cell.SourceTree
