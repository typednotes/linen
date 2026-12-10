/- An optional, byte-preserving Lake project snapshot for a signed Cell. -/
import Lean.Data.Json
import Linen.System.Process
import Std.Data.HashSet

namespace System.Cell

open Lean (Json FromJson ToJson fromJson? toJson)

/-- A validated tree of package-relative regular files. -/
structure SourceTree where
  private mk ::
  private header : ByteArray
  private files : Array (String × ByteArray)

namespace SourceTree

/-- Maximum encoded source attachment size, including its index. -/
def maxBytes : Nat := 64 * 1024 * 1024

private def maxHeaderBytes : Nat := 1024 * 1024
private def maxFiles : Nat := 4096

private structure FileInfo where
  path : String
  size : Nat
  deriving FromJson, ToJson

private def segments (path : String) : Except String (List String) := do
  let parts := path.splitOn "/"
  unless path.utf8ByteSize ≤ 1024 && parts.length ≤ 32 && parts.all (fun part =>
      !part.isEmpty && part != "." && part != ".." && part != ".git" && part != ".lake" &&
      part.utf8ByteSize ≤ 255 &&
      !part.any (fun c => c.toNat < 32 || c.toNat == 127 || c == '\\' || c == ':')) do
    throw s!"invalid Cell source path: {path}"
  return parts

private def renderHeader (index : Array FileInfo) : ByteArray :=
  (Json.mkObj [("version", toJson (1 : Nat)), ("files", toJson index)]).compress.toUTF8

private def checkIndex (index : Array FileInfo) (headerBytes : Nat) : Except String Nat := do
  unless index.size ≤ maxFiles && headerBytes ≤ maxHeaderBytes do
    throw "Cell source index exceeds its limit"
  let mut total := 4 + headerBytes
  let mut previous := ""
  let mut paths : Std.HashSet String := {}
  for file in index do
    let parts ← segments file.path
    unless previous < file.path do throw "Cell source paths must be unique and sorted"
    let mut parent := ""
    for part in parts.dropLast do
      parent := if parent.isEmpty then part else parent ++ "/" ++ part
      if paths.contains parent then throw s!"Cell source file is also a directory: {parent}"
    paths := paths.insert file.path
    previous := file.path
    total := total + file.size
    unless total ≤ maxBytes do throw "Cell source exceeds 64 MiB"
  unless paths.contains "lean-toolchain" &&
      (paths.contains "lakefile.lean" || paths.contains "lakefile.toml") do
    throw "Cell source requires lean-toolchain and a Lake configuration at its root"
  return total

/-- Encode the canonical index (four-byte little-endian length followed by
    UTF-8 JSON), then the raw bytes of each indexed file in order. -/
def encode (tree : SourceTree) : ByteArray := Id.run do
  let length := tree.header.size.toUInt32
  let lengthBytes := ByteArray.mk #[length.toUInt8, (length >>> 8).toUInt8,
    (length >>> 16).toUInt8, (length >>> 24).toUInt8]
  let mut bytes := lengthBytes ++ tree.header
  for (_, content) in tree.files do
    bytes := content.copySlice 0 bytes bytes.size content.size (exact := false)
  return bytes

/-- Decode a bounded source attachment, requiring the canonical index and
    exactly the declared file bytes. Paths are checked before any writes. -/
def decode (bytes : ByteArray) : Except String SourceTree := do
  unless 4 ≤ bytes.size && bytes.size ≤ maxBytes do throw "invalid Cell source attachment size"
  let length := bytes[0]!.toNat + (bytes[1]!.toNat <<< 8) +
    (bytes[2]!.toNat <<< 16) + (bytes[3]!.toNat <<< 24)
  unless length ≤ maxHeaderBytes && 4 + length ≤ bytes.size do
    throw "invalid Cell source index size"
  let header := bytes.extract 4 (4 + length)
  let some text := String.fromUTF8? header | throw "Cell source index is not UTF-8"
  let json ← Json.parse text
  let version ← json.getObjValAs? Nat "version"
  unless version == 1 do throw "unsupported Cell source index version"
  let index ← json.getObjValAs? (Array FileInfo) "files"
  unless renderHeader index == header do throw "Cell source index is not canonical"
  unless (← checkIndex index length) == bytes.size do throw "Cell source size differs from its index"
  let mut offset := 4 + length
  let mut files := #[]
  for file in index do
    files := files.push (file.path, bytes.extract offset (offset + file.size))
    offset := offset + file.size
  return ⟨header, files⟩

/-- Snapshot an explicitly selected Lake project. Skip `.git` and `.lake`
    at every level, collecting bounded regular files without following links.
    The producer must control the input directory during capture. -/
def capture (root : FilePath) : IO SourceTree := do
  unless (← root.symlinkMetadata).type == .dir do
    throw (IO.userError "Cell source must be a Lake project directory")
  let mut pending : List (FilePath × String) := [(root, "")]
  let mut files := #[]
  let mut total := 0
  let mut visited := 0
  repeat
    let (dir, relativeDir) :: rest := pending | break
    pending := rest
    for entry in ← dir.readDir do
      if entry.fileName == ".git" || entry.fileName == ".lake" then continue
      visited := visited + 1
      unless visited ≤ maxFiles do throw (IO.userError "Cell source has too many entries")
      let relative := if relativeDir.isEmpty then entry.fileName else relativeDir ++ "/" ++ entry.fileName
      discard <| IO.ofExcept ((segments relative).mapError IO.userError)
      let path := entry.path
      let metadata ← path.symlinkMetadata
      match metadata.type with
      | .dir => pending := (path, relative) :: pending
      | .file =>
        unless metadata.byteSize.toNat ≤ maxBytes - total do
          throw (IO.userError "Cell source exceeds 64 MiB")
        let content ← Process.readBounded (← IO.FS.Handle.mk path .read) (maxBytes - total)
        total := total + content.size
        files := files.push (relative, content)
      | _ => throw (IO.userError s!"Cell source requires regular files: {relative}")
  files := files.qsort (fun a b => a.1 < b.1)
  let index := files.map fun (path, content) => { path, size := content.size }
  let header := renderHeader index
  discard <| IO.ofExcept ((checkIndex index header.size).mapError IO.userError)
  return ⟨header, files⟩

/-- Read an optional project directory, treating only an absent path as none. -/
def captureOptional (root : FilePath) : IO (Option SourceTree) := do
  match ← root.symlinkMetadata.toBaseIO with
  | .error (.noFileOrDirectory ..) => return none
  | .error error => throw error
  | .ok _ => some <$> capture root

private def requireNew (path : FilePath) : IO Unit := do
  match ← path.symlinkMetadata.toBaseIO with
  | .error (.noFileOrDirectory ..) => pure ()
  | .error error => throw error
  | .ok _ => throw (IO.userError s!"Cell source output already exists: {path}")

/-- Restore regular files to a new directory in caller-controlled staging.
    Check actual filesystem names as they are created to also catch aliases
    such as case or Unicode-normalization collisions. -/
def writeFiles (tree : SourceTree) (root : FilePath) : IO Unit := do
  requireNew root
  IO.FS.createDir root
  let mut directories : Std.HashSet String := {}
  for (relative, content) in tree.files do
    let parts := relative.splitOn "/"
    let mut parent := root
    for part in parts.dropLast do
      parent := parent / part
      unless directories.contains parent.toString do
        requireNew parent
        IO.FS.createDir parent
        directories := directories.insert parent.toString
    let path := root / relative
    requireNew path
    IO.FS.writeBinFile path content

end SourceTree
end System.Cell
