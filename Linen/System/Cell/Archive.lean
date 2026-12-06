/- Indexed ZIP transport for signed Cell packages. -/
import Linen.System.Process

namespace System.Cell.Archive

/-- The only files a portable Cell archive can carry. -/
inductive Member where
  | manifest | signature | worker | intent | constraints | contract
  deriving DecidableEq, BEq, Repr

/-- The fixed names accepted by both directory packages and archives. -/
def Member.name : Member → String
  | .manifest => "manifest.json"
  | .signature => "manifest.asc"
  | .worker => "worker"
  | .intent => "intent.json"
  | .constraints => "constraints.json"
  | .contract => "contract.json"

private def required : List Member := [.manifest, .signature, .worker]
private def records : List Member := [.intent, .constraints, .contract]

private def Member.limit (workerLimit : Nat) : Member → Nat
  | .manifest | .signature => 65536
  | .worker => workerLimit
  | .intent | .constraints | .contract => 4 * 1024 * 1024

private def archiveLimit (workerLimit : Nat) : Nat := workerLimit + 13 * 1024 * 1024

/-- Captured files with a unique, complete set of fixed archive names. -/
structure Contents where
  private mk ::
  /-- Entries are payload bytes, with archive metadata discarded. -/
  entries : List (Member × ByteArray)

/-- Read a member by its package name, applying the caller's own byte limit. -/
def Contents.read (contents : Contents) (name : String) (limit : Nat) : IO ByteArray := do
  let some (_, bytes) := contents.entries.find? (fun (member, _) => member.name == name)
    | throw (IO.userError s!"missing Cell archive member {name}")
  unless bytes.size ≤ limit do throw (IO.userError s!"Cell archive member {name} exceeds its byte limit")
  return bytes

/-- Whether this package carries all three optional authoring records. -/
def Contents.hasRecords (contents : Contents) : Bool :=
  contents.entries.any (fun (member, _) => member == .intent)

private def checkMembers (names : List Member) : Except String Unit := do
  unless names.length == names.eraseDups.length do throw "duplicate Cell archive member"
  unless required.all names.contains && (records.all names.contains || !records.any names.contains) do
    throw "Cell archive requires a manifest, signature and worker, and either all or no authoring records"

private def checked (entries : List (Member × ByteArray)) : Except String Contents := do
  checkMembers (entries.map Prod.fst)
  return ⟨entries⟩

private def regular (path : FilePath) (limit : Nat) : IO Unit := do
  let metadata ← path.symlinkMetadata
  unless metadata.type == .file && metadata.byteSize.toNat ≤ limit do
    throw (IO.userError "Cell archive input must be a regular file within its byte limit")

/-- Snapshot the fixed files from a signed package directory. The caller must
    authenticate the captured bytes before publishing or executing them. -/
def capture (directory : FilePath) (workerLimit : Nat) : IO Contents := do
  let read (member : Member) : IO (Member × ByteArray) := do
    let path := directory / member.name
    let limit := member.limit workerLimit
    regular path limit
    return (member, ← Process.readBounded (← IO.FS.Handle.mk path .read) limit)
  let files ← required.mapM read
  let mut attachments := []
  for member in records do
    let path := directory / member.name
    match ← path.symlinkMetadata.toBaseIO with
    | .error (.noFileOrDirectory ..) => pure ()
    | .error error => throw error
    | .ok _ => attachments := attachments ++ [← read member]
  IO.ofExcept ((checked (files ++ attachments)).mapError IO.userError)

private def unzipEnv : Array (String × Option String) :=
  #[ ("UNZIP", none), ("UNZIPOPT", none), ("ZIPINFO", none), ("ZIPINFOOPT", none) ]

/-- The central directory of a `.cell` archive, with no inflated members. -/
structure Index where
  private mk ::
  private path : FilePath
  private members : List Member
  private workerLimit : Nat

/-- Open a ZIP central directory. Only the six fixed names are accepted, and
    every required member has one index entry. -/
def openIndex (path : FilePath) (workerLimit : Nat) : IO Index := do
  regular path (archiveLimit workerLimit)
  let path ← IO.FS.realPath path
  let names ← Process.runBytesBounded "unzip" #["-Z", "-1", "--", path.toString] 10000 1024 unzipEnv
  let some listing := String.fromUTF8? names | throw (IO.userError "Cell archive has an invalid ZIP index")
  let members ← IO.ofExcept ((do
    unless listing.endsWith "\n" do throw "invalid Cell archive index"
    let members ← (listing.splitOn "\n").dropLast.mapM fun name => do
      let some member := (required ++ records).find? (fun member => member.name == name)
        | throw "unknown Cell archive member"
      return member
    checkMembers members
    return members : Except String (List Member)).mapError IO.userError)
  return ⟨path, members, workerLimit⟩

/-- Inflate only the named, bounded ZIP member. The archive utility writes
    bytes to stdout and never extracts archive paths to the filesystem. -/
def Index.read (index : Index) (name : String) (limit : Nat) : IO ByteArray := do
  let some member := index.members.find? (·.name == name)
    | throw (IO.userError s!"missing Cell archive member {name}")
  Process.runBytesBounded "unzip" #["-p", "--", index.path.toString, member.name] 30000
    (min limit (member.limit index.workerLimit)) unzipEnv

/-- Capture all indexed member bytes before verifying and unpacking them. -/
def Index.snapshot (index : Index) : IO Contents := do
  let entries ← index.members.mapM fun member => do
    return (member, ← index.read member.name (member.limit index.workerLimit))
  return ⟨entries⟩

/-- Either indexed transport input or a captured package being published. -/
inductive Source where
  | indexed (index : Index)
  | captured (contents : Contents)

/-- Get the same named member from either transport representation. -/
def Source.read (source : Source) (name : String) (limit : Nat) : IO ByteArray :=
  match source with
  | .indexed index => index.read name limit
  | .captured contents => contents.read name limit

/-- Write captured package members with fixed names into a private staging directory. -/
def Contents.writeFiles (contents : Contents) (dir : FilePath) : IO Unit := do
  for (member, bytes) in contents.entries do
    IO.FS.writeBinFile (dir / member.name) bytes

/-- Serialize the captured members to a ZIP file in private staging. -/
def Contents.writeArchive (contents : Contents) (staging : FilePath) (workerLimit : Nat) : IO FilePath := do
  let members := staging / "members"
  IO.FS.createDir members
  contents.writeFiles members
  let names := contents.entries.toArray.map (fun (member, _) => member.name)
  let archive := staging / "package.cell"
  let packed ← Process.run "zip" (#["-q", "-X", archive.toString] ++ names) 60000
    (cwd := members) (env := #[("ZIPOPT", none)])
  unless packed.ok do throw (IO.userError (packed.describe "zip"))
  regular archive (archiveLimit workerLimit)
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
