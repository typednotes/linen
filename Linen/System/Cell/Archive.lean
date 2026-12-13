/- Indexed ZIP transport for a signed Cell release. -/
import Linen.System.Cell.SourceTree

namespace System.Cell.Archive

/-- All archive names are fixed or generated from a bounded variant ordinal. -/
inductive Member where
  | manifest | signature | intent | constraints | contract | systemSpec | source
  | worker (ordinal : Nat)
  | library (ordinal : Nat)
  | sharedLibrary (ordinal : Nat)
  deriving BEq

/-- The exact ZIP member name. -/
def Member.name : Member → String
  | .manifest => "manifest.toml"
  | .signature => "manifest.asc"
  | .intent => "intent.json"
  | .constraints => "constraints.json"
  | .contract => "contract.json"
  | .systemSpec => "system-spec.lean"
  | .source => "source.bundle"
  | .worker ordinal => s!"workers/{ordinal}"
  | .library ordinal => s!"lib/{ordinal}.a"
  | .sharedLibrary ordinal => s!"lib/{ordinal}.shared"

/-- Bounded count of supported runtime variants. -/
def maxVariants : Nat := 8

/-- Required shared authoring files. -/
def records : List Member := [.intent, .constraints, .contract, .systemSpec]

/-- Byte ceiling by member, applied before verification. -/
def Member.limit (workerLimit : Nat) : Member → Nat
  | .manifest => 4 * 1024 * 1024
  | .signature => 65536
  | .worker _ | .library _ | .sharedLibrary _ => workerLimit
  | .intent | .constraints | .contract | .systemSpec => 4 * 1024 * 1024
  | .source => SourceTree.maxBytes

private def archiveLimit (workerLimit : Nat) : Nat :=
  3 * maxVariants * workerLimit + SourceTree.maxBytes + 24 * 1024 * 1024

private def unzipEnv : Array (String × Option String) :=
  #[("UNZIP", none), ("UNZIPOPT", none), ("ZIPINFO", none), ("ZIPINFOOPT", none)]

/-- ZIP metadata without inflated members. -/
structure Index where
  private mk ::
  private path : FilePath
  private members : List Member
  private workerLimit : Nat

private def fixed : List Member := [.manifest, .signature] ++ records

private def workers (count : Nat) : List Member := (List.range count).map Member.worker

/-- Open the central directory using only expected literal member names. -/
def openIndex (path : FilePath) (workerLimit : Nat) : IO Index := do
  let metadata ← path.symlinkMetadata
  unless metadata.type == .file && metadata.byteSize.toNat ≤ archiveLimit workerLimit do
    throw (IO.userError "Cell archive must be a regular file within its byte limit")
  let path ← IO.FS.realPath path
  let names ← Process.runBytesBounded "unzip" #["-Z", "-1", "--", path.toString] 10000 1024 unzipEnv
  let some listing := String.fromUTF8? names | throw (IO.userError "invalid Cell ZIP index")
  let members ← IO.ofExcept ((do
    unless listing.endsWith "\n" do throw "invalid Cell ZIP index"
    let names := (listing.splitOn "\n").dropLast
    unless names.length == names.eraseDups.length do throw "duplicate Cell archive member"
     let allowed := fixed ++ [Member.source] ++ workers maxVariants ++
       (List.range maxVariants).flatMap fun ordinal => [.library ordinal, .sharedLibrary ordinal]
    names.mapM fun name => do
      let some member := allowed.find? (·.name == name) | throw "unknown Cell archive member"
      return member : Except String (List Member)).mapError IO.userError)
  return ⟨path, members, workerLimit⟩

/-- Match the ZIP index exactly against the signed release's expected files. -/
def Index.check (index : Index) (count : Nat) (libraries : List Nat) (source : Bool)
    (sharedLibraries : List Nat := []) : IO Unit := do
  let expected := fixed ++ workers count ++ libraries.map Member.library ++
    sharedLibraries.map Member.sharedLibrary ++
    (if source then [Member.source] else [])
  unless index.members.length == expected.length && expected.all index.members.contains do
    throw (IO.userError "Cell archive members differ from its signed release manifest")

/-- Inflate only a bounded literal member to stdout. Never extract ZIP paths. -/
def Index.read (index : Index) (member : Member) (limit : Nat) : IO ByteArray := do
  unless index.members.contains member do
    throw (IO.userError s!"missing Cell archive member {member.name}")
  Process.runBytesBounded "unzip" #["-p", "--", index.path.toString, member.name] 30000
    (min limit (member.limit index.workerLimit)) unzipEnv

/-- Zip staged files in the release layout without directory index entries. -/
def write (staging directory : FilePath) (count : Nat) (libraries : List Nat) (source : Bool)
    (sharedLibraries : List Nat := []) : IO FilePath := do
  let names := fixed ++ workers count ++ libraries.map Member.library ++
    sharedLibraries.map Member.sharedLibrary ++
    (if source then [Member.source] else [])
  let archive := staging / "package.cell"
  let packed ← Process.run "zip" (#["-q", "-X", archive.toString] ++ names.toArray.map Member.name)
    120000 (cwd := directory) (env := #[("ZIPOPT", none)])
  unless packed.ok do throw (IO.userError (packed.describe "zip"))
  return archive

/-- Publish a file or directory staged beside a new local path. Verification
    and writes complete in private before the final same-filesystem rename. -/
def publish (destination : FilePath) (stage : FilePath → IO FilePath) : IO Unit := do
  let some name := destination.fileName | throw (IO.userError "provide a new Cell output path")
  unless name != "." && name != ".." do throw (IO.userError "provide a new Cell output path")
  let parent ← IO.FS.realPath (destination.parent.getD ⟨"."⟩)
  let target := parent / name
  let checkNew : IO Unit := do
    match ← target.symlinkMetadata.toBaseIO with
    | .error (.noFileOrDirectory ..) => pure ()
    | .error error => throw error
    | .ok _ => throw (IO.userError "Cell output path already exists")
  checkNew
  let result ← Process.run "mktemp" #["-d", (parent / ".linen-cell.XXXXXXXX").toString] 10000
  unless result.ok do throw (IO.userError (result.describe "mktemp"))
  let staging : FilePath := ⟨result.stdout.trimAsciiEnd.toString⟩
  try
    let output ← stage staging
    checkNew
    IO.FS.rename output target
  finally IO.FS.removeDirAll staging

end System.Cell.Archive
