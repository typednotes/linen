/- Versioned native Lean cells. A compiler attests a reusable worker and a
Lean caller binds its wire codecs before calling the already compiled code. -/
import Linen.Control.Monad.Effect
import Linen.Crypto.SHA256
import Linen.Data.Hex
import Linen.Data.Name
import Linen.System.Git.Commit
import Linen.System.Git.Remote
import Linen.System.Worker
import Linen.System.Worker.Rpc
import Linen.System.Cell.Version
import Linen.System.Cell.Archive
import Linen.System.Cell.Standalone
import Lake.Toml

namespace System.Cell

open Lean (Json Name FromJson ToJson fromJson? toJson)
open Control.Resource (Owned Program)

/-- Canonical SHA-256 digest, serialized as lowercase hexadecimal. -/
structure Digest where
  private mk ::
  /-- The 64 hexadecimal digits. -/
  hex : String
  deriving DecidableEq, Repr

/-- Validate a digest supplied as text. -/
def Digest.check (text : String) : Except String Digest :=
  if text.length == 64 && text.all (fun c => c.isDigit || ('a' ≤ c && c ≤ 'f'))
  then .ok ⟨text⟩ else .error "expected a lowercase SHA-256 digest"

instance : ToJson Digest := ⟨fun d => .str d.hex⟩
instance : FromJson Digest := ⟨fun j => j.getStr? >>= Digest.check⟩

/-- Hash exact bytes. -/
def Digest.ofBytes (bytes : ByteArray) : IO Digest :=
  return ⟨Data.Hex.encode (← Crypto.SHA256.digest bytes)⟩

/-- Domain of a content-addressed cell reference. -/
inductive RefKind where
  | intent | policy | contract | codec | build | manifest | artifact | lock | source | systemSpec | library

/-- A digest named by its use in the cell format. -/
structure Ref (_kind : RefKind) where
  /-- Content digest. -/
  digest : Digest
  deriving DecidableEq, Repr

instance : ToJson (Ref k) := ⟨fun r => toJson r.digest⟩
instance : FromJson (Ref k) := ⟨fun j => return ⟨← fromJson? j⟩⟩

/-- Immutable Git coordinates for a Lean implementation. -/
structure GitSource where
  private mk ::
  /-- Repository URL. -/
  repository : String
  /-- Exact Git commit. -/
  commit : Git.CommitSha
  /-- Relative project path, or `.` for the root. -/
  project : String
  /-- Module containing the implementation. -/
  moduleName : Name
  /-- Fully qualified Lean declaration. -/
  declaration : Name
  deriving DecidableEq, Repr

/-- Check producer coordinates before writing or accepting a manifest. -/
def GitSource.check (repository commit project moduleName declaration : String) :
    Except String GitSource := do
  discard (Git.Repository.parse repository true)
  let some sha := Git.CommitSha.ofString? commit | throw "cell source requires a full Git commit"
  let project := if project.isEmpty then "." else project
  unless project.length ≤ 512 && (project == "." || (project.splitOn "/").all Git.Repository.isSegment) do
    throw "invalid cell project path"
  unless !moduleName.isEmpty && moduleName.length ≤ 128 &&
      !declaration.isEmpty && declaration.length ≤ 128 do
    throw "invalid cell module or declaration length"
  return ⟨repository, sha, project, ← Data.Name.parse moduleName, ← Data.Name.parse declaration⟩

instance : ToJson GitSource := ⟨fun s => Json.mkObj [
  ("repository", toJson s.repository), ("commit", toJson s.commit.hex), ("project", toJson s.project),
  ("module", toJson s.moduleName.toString), ("declaration", toJson s.declaration.toString)]⟩

instance : FromJson GitSource := ⟨fun j => do
  let project ← match j.getObjVal? "project" with
    | .error _ | .ok .null => pure "."
    | .ok value => value.getStr?
  GitSource.check (← j.getObjValAs? String "repository") (← j.getObjValAs? String "commit")
    project (← j.getObjValAs? String "module") (← j.getObjValAs? String "declaration")⟩

/-- The authoring records and source coordinates that identify a cell revision. -/
structure Revision where
  /-- Exact user intent and acceptance examples. -/
  intentSha256 : Ref .intent
  /-- Independently approved platform ceiling. -/
  constraintsSha256 : Ref .policy
  /-- Lean signature declaration and contract source. -/
  contractSha256 : Ref .contract
  /-- Implementation to which the contract applies. -/
  source : GitSource
  deriving DecidableEq, Repr, ToJson, FromJson

/-- Compatibility profile independently selected by the consumer. -/
structure Runtime where
  /-- Exact Lean compiler/toolchain identity. -/
  leanToolchain : String
  /-- Target triple. -/
  target : String
  /-- Native execution ABI identity. -/
  runtimeAbi : String
  /-- Version of the compiler's admission and audit checks. -/
  auditVersion : String
  /-- Versioned ordered input and dependent result codecs. -/
  codecSha256 : Ref .codec
  deriving DecidableEq, Repr, ToJson, FromJson

private def validRuntimeLabel (s : String) : Bool :=
  !s.isEmpty && s.length ≤ 128 && s.all (fun c => c.toNat > 32 && c.toNat < 127)

private def Runtime.validate (p : Runtime) : Except String Unit := do
  unless [p.leanToolchain, p.target, p.runtimeAbi, p.auditVersion].all validRuntimeLabel do
    throw "invalid cell runtime profile"

/-- A direct dependency of a named cell release. The dependency uses the
parent's target and Lean toolchain and specifies its own wire and audit profile. -/
structure Dependency where
  /-- Name in the authorized project catalog. -/
  name : ReleaseName
  /-- Exact or compatible semantic version. -/
  version : VersionRequirement
  /-- Required public Lean contract. -/
  contract : Ref .contract
  /-- Approved effect policy. -/
  policy : Ref .policy
  /-- Required wire codecs. -/
  codec : Ref .codec
  /-- Required execution ABI. -/
  runtimeAbi : String
  /-- Required compiler audit version. -/
  auditVersion : String
  deriving DecidableEq, Repr, ToJson, FromJson

private def checkDependencies (release : Option Release) (dependencies : List Dependency) :
    Except String (List Dependency) := do
  if dependencies.isEmpty then return []
  let some release := release | throw "dependencies require a named cell release"
  let ordered := dependencies.mergeSort (fun a b => a.name.value ≤ b.name.value)
  let mut previous := none
  for dependency in ordered do
    if dependency.name == release.name then throw "a cell cannot depend on itself"
    if previous == some dependency.name then throw s!"duplicate cell dependency {dependency.name}"
    unless validRuntimeLabel dependency.runtimeAbi && validRuntimeLabel dependency.auditVersion do
      throw s!"invalid runtime profile for dependency {dependency.name}"
    previous := some dependency.name
  return ordered

/-- Digests of the actual compiler inputs. The builder resolves imports and
lock files before computing these digests. -/
structure BuildInputs where
  /-- Admitted source, including the contract and compiled capability arguments. -/
  sourceSha256 : Digest
  /-- Generated worker wrapper and codecs. -/
  wrapperSha256 : Digest
  /-- Transitive dependency sources and their lock files. -/
  dependenciesSha256 : Digest
  /-- Native link inputs and compiler/linker options. -/
  linkSha256 : Digest
  deriving ToJson, FromJson

/-- Compute a build key from compilation inputs and the runtime profile. The
authoring record is intentionally independent of native cache identity. -/
def BuildInputs.key (inputs : BuildInputs) (runtime : Runtime) : IO (Ref .build) := do
  let record := Json.arr #[.str "linen.cell.build.v1", toJson inputs, toJson runtime]
  return ⟨← Digest.ofBytes record.compress.toUTF8⟩

/-- A compiler attestation for a static archive or shared library. -/
structure NativeLibrary where
  /-- Version 1 ABI entry point: a Lean `String → IO String` with positional JSON-RPC framing. -/
  symbol : String
  /-- Exact Lean compiler revision used to build the archive. -/
  leanCommit : String
  /-- Digest of the library bytes. -/
  sha256 : Ref .library
  /-- Length of the library bytes. -/
  bytes : Nat
  deriving DecidableEq, Repr, ToJson, FromJson

private def NativeLibrary.validate (library : NativeLibrary) (limit : Nat) : Except String Unit := do
  unless library.symbol.startsWith "linen_cell_" && library.symbol.length > 11 &&
      library.symbol.length ≤ 128 &&
      library.symbol.all (fun c => c.toNat < 128 && (c.isAlphanum || c == '_')) do
    throw "invalid Cell native entry point"
  unless Git.CommitSha.isValid library.leanCommit do throw "invalid Cell native Lean compiler revision"
  unless 8 < library.bytes && library.bytes ≤ limit do throw "invalid Cell native library size"

/-- A compiler attestation for a native worker and optional in-process library. -/
structure Manifest where
  private mk ::
  /-- Immutable authoring records. -/
  revision : Revision
  /-- Digest of the actual compiler inputs. -/
  buildKey : Ref .build
  /-- Required execution profile. -/
  runtime : Runtime
  /-- Digest of the executable bytes. -/
  artifactSha256 : Ref .artifact
  /-- Length of the executable bytes. -/
  artifactBytes : Nat
  /-- Semantic release identity, when the compiler published this variant under a name and version. -/
  release : Option Release
  /-- Direct signed dependencies, in name order. -/
  dependencies : List Dependency
  /-- Digest of the optional complete Lake project attachment. -/
  sourceSha256 : Option (Ref .source)
  /-- Digest of the authored Lean system specification. -/
  systemSpecSha256 : Option (Ref .systemSpec)
  /-- Optional native static library for this exact target and Lean compiler. -/
  library : Option NativeLibrary
  /-- Optional native shared library for this exact target and Lean compiler. -/
  sharedLibrary : Option NativeLibrary
  deriving DecidableEq, Repr

/-- The format of a compiler-attested single worker. -/
def manifestVersion : Nat := 2

/-- The format that requires dependency-aware admission. -/
def dependencyManifestVersion : Nat := 3

/-- Byte limit for one native worker executable. -/
def maxArtifactBytes : Nat := 128 * 1024 * 1024

private def Manifest.checked (revision : Revision) (buildKey : Ref .build)
    (runtime : Runtime) (artifactSha256 : Ref .artifact) (artifactBytes : Nat)
    (release : Option Release) (dependencies : List Dependency := [])
    (sourceSha256 : Option (Ref .source) := none)
    (systemSpecSha256 : Option (Ref .systemSpec) := none)
    (library sharedLibrary : Option NativeLibrary := none) : Except String Manifest := do
  runtime.validate
  unless 0 < artifactBytes && artifactBytes ≤ maxArtifactBytes do throw "invalid cell artifact size"
  if let some library := library then library.validate maxArtifactBytes
  if let some library := sharedLibrary then library.validate maxArtifactBytes
  return ⟨revision, buildKey, runtime, artifactSha256, artifactBytes, release,
     ← checkDependencies release dependencies, sourceSha256, systemSpecSha256, library, sharedLibrary⟩

instance : ToJson Manifest := ⟨fun m => Json.mkObj ([
    ("version", toJson (if m.dependencies.isEmpty then manifestVersion else dependencyManifestVersion)),
    ("revision", toJson m.revision), ("buildKey", toJson m.buildKey),
    ("runtime", toJson m.runtime), ("artifactSha256", toJson m.artifactSha256),
    ("artifactBytes", toJson m.artifactBytes)] ++
  (m.release.toList.map fun release => ("release", toJson release)) ++
   (if m.dependencies.isEmpty then [] else [("dependencies", toJson m.dependencies)]) ++
   (m.sourceSha256.toList.map fun digest => ("sourceSha256", toJson digest)) ++
   (m.systemSpecSha256.toList.map fun digest => ("systemSpecSha256", toJson digest)) ++
    (m.library.toList.map fun library => ("library", toJson library)) ++
    (m.sharedLibrary.toList.map fun library => ("sharedLibrary", toJson library)))⟩

instance : FromJson Manifest := ⟨fun j => do
  let version ← j.getObjValAs? Nat "version"
  let dependencies ← if version == dependencyManifestVersion then do
    let dependencies ← j.getObjValAs? (List Dependency) "dependencies"
    if dependencies.isEmpty then throw "dependency manifest must declare dependencies"
    pure dependencies
  else if version == manifestVersion then do
    if (j.getObjVal? "dependencies").isOk then throw "dependencies require a version 3 manifest"
    pure []
  else throw "unsupported cell manifest version"
  let release ← (j.getObjVal? "release").toOption.mapM fromJson?
  Manifest.checked (← j.getObjValAs? Revision "revision") (← j.getObjValAs? (Ref .build) "buildKey")
    (← j.getObjValAs? Runtime "runtime") (← j.getObjValAs? (Ref .artifact) "artifactSha256")
    (← j.getObjValAs? Nat "artifactBytes") release dependencies
    (← (j.getObjVal? "sourceSha256").toOption.mapM fromJson?)
    (← (j.getObjVal? "systemSpecSha256").toOption.mapM fromJson?)
    (← (j.getObjVal? "library").toOption.mapM fromJson?)
    (← (j.getObjVal? "sharedLibrary").toOption.mapM fromJson?)⟩

/-- Make a manifest for an already built and checked executable. Only the
trusted compiler can attest that these are the outputs of those inputs. -/
def Manifest.make (revision : Revision) (inputs : BuildInputs) (runtime : Runtime)
    (artifact : ByteArray) : IO Manifest := do
  unless 0 < artifact.size && artifact.size ≤ maxArtifactBytes do
    throw (IO.userError "invalid cell artifact size")
  let key ← inputs.key runtime
  let digest ← Digest.ofBytes artifact
  IO.ofExcept ((Manifest.checked revision key runtime ⟨digest⟩ artifact.size none).mapError IO.userError)

/-- Attach a semantic release before rendering and signing the manifest. Supply
the direct dependencies together with the release. Neither changes the native
build key. Any dependencies used during compilation belong in `BuildInputs`. -/
def Manifest.withRelease (manifest : Manifest) (release : Release)
    (dependencies : List Dependency := []) : Except String Manifest := do
  let dependencies ← checkDependencies (some release) dependencies
  return { manifest with release := some release, dependencies }

/-- Bind a validated Lake project snapshot before rendering and signing.
    This attachment changes the manifest pin, but not the native build key. -/
def Manifest.withSource (manifest : Manifest) (source : SourceTree) : IO Manifest :=
  return { manifest with sourceSha256 := some ⟨← Digest.ofBytes source.encode⟩ }

/-- Bind the exact UTF-8 text of the system's Lean specification before signing.
    The producer is responsible for elaborating the type in its build environment. -/
def Manifest.withSystemSpec (manifest : Manifest) (type : String) : IO Manifest := do
  unless !type.trimAscii.isEmpty && type.utf8ByteSize ≤ 4 * 1024 * 1024 do
    throw (IO.userError "Cell system specification must be a nonempty Lean type within 4 MiB")
  return { manifest with systemSpecSha256 := some ⟨← Digest.ofBytes type.toUTF8⟩ }

private def hasStaticArchiveHeader (bytes : ByteArray) : Bool :=
  bytes.extract 0 8 == "!<arch>\n".toUTF8

/-- Attest a self-contained (non-thin) static library built for the same
    target and contract. The producer owns the entry point and ABI audit. -/
def Manifest.withNativeLibrary (manifest : Manifest) (symbol leanCommit : String)
    (bytes : ByteArray) : IO Manifest := do
  unless hasStaticArchiveHeader bytes do throw (IO.userError "expected a regular static .a archive")
  let library : NativeLibrary := ⟨symbol, leanCommit, ⟨← Digest.ofBytes bytes⟩, bytes.size⟩
  IO.ofExcept ((library.validate maxArtifactBytes).mapError IO.userError)
  return { manifest with library := some library }

-- Accept ELF shared objects and 64-bit little-endian Mach-O dylibs. The system
-- loader makes the final architecture and native dependency checks.
private def hasSharedLibraryHeader (bytes : ByteArray) : Bool :=
  (bytes.size ≥ 18 && bytes.extract 0 4 == ByteArray.mk #[0x7f, 69, 76, 70] &&
    bytes[5]! == 1 && bytes.extract 16 18 == ByteArray.mk #[3, 0]) ||
  (bytes.size ≥ 16 && bytes.extract 0 4 == ByteArray.mk #[0xcf, 0xfa, 0xed, 0xfe] &&
    bytes.extract 12 16 == ByteArray.mk #[6, 0, 0, 0])

/-- Attest a shared library implementing the same entry ABI as the static
    library. The compiler owns initialization and native dependency linkage. -/
def Manifest.withSharedLibrary (manifest : Manifest) (symbol leanCommit : String)
    (bytes : ByteArray) : IO Manifest := do
  unless hasSharedLibraryHeader bytes do throw (IO.userError "expected an ELF shared object or Mach-O dylib")
  let library : NativeLibrary := ⟨symbol, leanCommit, ⟨← Digest.ofBytes bytes⟩, bytes.size⟩
  IO.ofExcept ((library.validate maxArtifactBytes).mapError IO.userError)
  return { manifest with sharedLibrary := some library }

/-- Return the exact UTF-8 text that a producer can sign with detached OpenPGP. -/
def Manifest.render (m : Manifest) : String := (toJson m).compress

private def signText (text fingerprint : String) : IO String := do
  unless [40, 64].contains fingerprint.length && (Data.Hex.decode fingerprint).isSome do
    throw (IO.userError "provide a complete compiler signing-key fingerprint")
  let result ← Process.run "gpg"
    #["--no-options", "--batch", "--no-tty", "--pinentry-mode", "cancel", "--armor", "--detach-sign",
      "--local-user", fingerprint ++ "!", "--output", "-"] 30000 (input := some text)
  unless result.ok && result.stdout.startsWith "-----BEGIN PGP SIGNATURE-----" do
    throw (IO.userError "cell compiler signing failed")
  return result.stdout

/-- Sign the rendered manifest with a compiler's explicitly selected OpenPGP
key. Store the returned armor beside the exact text from `render`. -/
def Manifest.sign (m : Manifest) (fingerprint : String) : IO String :=
  signText m.render fingerprint

/-- Pin the exact signed manifest bytes, including their artifact digest. -/
def manifestPin (text : String) : IO (Ref .manifest) :=
  return ⟨← Digest.ofBytes text.toUTF8⟩

/-- A configured HTTPS base URL. Its paths use plain segments. -/
structure HttpsBase where
  private mk ::
  /-- Base URL without a trailing slash. -/
  url : String

/-- Validate an HTTPS base for artifacts or a trusted worker. There is no
userinfo, query, fragment, percent escaping, or relative path component. -/
def HttpsBase.check (url : String) : Except String HttpsBase := do
  unless url.startsWith "https://" && url.utf8ByteSize ≤ 2048 do throw "a cell URL must use HTTPS"
  let root := if url.endsWith "/" then (url.dropEnd 1).toString else url
  let authority :: path := ((root.drop 8).toString).splitOn "/" | throw "invalid cell URL"
  let host ← match authority.splitOn ":" with
    | [host] => pure host
    | [host, port] =>
      match port.toNat? with
      | some n => if 0 < n && n ≤ 65535 then pure host else throw "invalid cell port"
      | none => throw "invalid cell port"
    | _ => throw "invalid cell authority"
  let validDns := (host.splitOn ".").all fun label =>
    !label.isEmpty && label.all (fun c => c.isAlphanum || c == '-')
  unless validDns && path.all Git.Repository.isSegment do throw "invalid cell URL path or host"
  return ⟨root⟩

/-- Where a package's fixed manifest, signature, and worker names are resolved.
    A local location may be a directory or a `.cell` archive. -/
inductive Location where
  | local (directory : FilePath)
  | https (base : HttpsBase)

private def readFile (path : FilePath) (limit : Nat) : IO ByteArray := do
  let info ← path.metadata
  unless info.type == .file && info.byteSize.toNat ≤ limit do
    throw (IO.userError "cell input is not a regular file within the byte limit")
  Process.readBounded (← IO.FS.Handle.mk path .read) limit

private def download (base : HttpsBase) (file : String) (limit : Nat)
    (body : Option FilePath := none) : IO ByteArray := do
  let args := #["--disable", "--proto", "=https", "--fail", "--silent", "--show-error",
    "--globoff", "--max-filesize", toString limit, "--connect-timeout", "10", "--max-time", "30"]
  let args := match body with
    | none => args
    | some file => args ++ #["--header", "Content-Type: application/json", "--data-binary", "@" ++ file.toString]
  Process.runBytesBounded "curl" (args ++ #["--", base.url ++ "/" ++ file]) 31000 limit

private def Location.read (location : Location) (file : String) (limit : Nat) : IO ByteArray :=
  match location with
  | .local dir => readFile (dir / file) limit
  | .https url => download url file limit

/-- Admission data from the host, independently of the package being opened. -/
structure Admission where
  /-- Digest from the selected graph placement. -/
  pin : Ref .manifest
  /-- Local runtime, audit, and codec requirements. -/
  runtime : Runtime
  /-- Compiler public keys from trusted configuration. -/
  keyring : FilePath

/-- A signed package with matching runtime and checked executable bytes.
Only the verifier constructs this handle. -/
structure Verified where
  private mk ::
  /-- Authenticated build record. -/
  manifest : Manifest
  /-- Actual digest of the authenticated manifest text. -/
  pin : Ref .manifest
  private artifact : ByteArray

private def requireUtf8 (bytes : ByteArray) : IO String :=
  match String.fromUTF8? bytes with
  | some text => pure text
  | none => throw (IO.userError "cell text is not UTF-8")

private def parseManifest (text : String) : IO Manifest :=
  IO.ofExcept ((Json.parse text >>= fromJson?).mapError IO.userError)

private def checkArtifact (manifest : Manifest) (bytes : ByteArray) : IO Unit := do
  unless bytes.size == manifest.artifactBytes && (← Digest.ofBytes bytes) == manifest.artifactSha256.digest do
    throw (IO.userError "cell worker does not match its manifest")

private def verifySignature (text : String) (signature : ByteArray) (keyring : FilePath) : IO Unit := do
  let keyring ← IO.FS.realPath keyring
  IO.FS.withTempDir fun dir => do
    let signaturePath := dir / "manifest.asc"
    IO.FS.writeBinFile signaturePath signature
    let result ← Process.run "gpgv"
      #["--homedir", dir.toString, "--keyring", keyring.toString, "--", signaturePath.toString, "-"]
      30000 (input := some text)
    unless result.ok do throw (IO.userError "cell compiler signature verification failed")

private structure ReleaseVariant where
  worker : String
  manifest : Manifest

private structure ReleaseIndex where
  release : Release
  variants : Array ReleaseVariant

private structure Variant where
  manifest : Manifest
  pin : Ref .manifest

open Lake.Toml in
private def renderRelease (record : ReleaseIndex) (first : Manifest) : String :=
  let release := record.release
  let revision := first.revision
  let source := revision.source
  let provenance : Table :=
    ({} : Table) |>.insert `repository source.repository |>.insert `commit source.commit.hex
      |>.insert `project source.project |>.insert `module source.moduleName.toString
      |>.insert `declaration source.declaration.toString
  let files : Table :=
    ({} : Table) |>.insert `intent revision.intentSha256.digest.hex
      |>.insert `constraints revision.constraintsSha256.digest.hex
      |>.insert `contract revision.contractSha256.digest.hex
      |>.insertSome `systemSpec (first.systemSpecSha256.map (·.digest.hex))
      |>.insertSome `source (first.sourceSha256.map (·.digest.hex))
  let dependencies : Array Table := first.dependencies.toArray.map fun d =>
    ({} : Table) |>.insert `name d.name.value |>.insert `version (toString d.version)
      |>.insert `contract d.contract.digest.hex |>.insert `policy d.policy.digest.hex
      |>.insert `codec d.codec.digest.hex |>.insert `abi d.runtimeAbi |>.insert `audit d.auditVersion
  let targets : Array Table := record.variants.mapIdx fun ordinal item =>
    let m := item.manifest
    let runtime := m.runtime
    let attachment (member : Archive.Member) (lib : NativeLibrary) :=
      ({} : Table) |>.insert `path member.name
        |>.insert `symbol lib.symbol |>.insert `leanCommit lib.leanCommit
        |>.insert `sha256 lib.sha256.digest.hex |>.insert `bytes lib.bytes
    ({} : Table) |>.insert `target runtime.target |>.insert `worker item.worker
      |>.insert `toolchain runtime.leanToolchain |>.insert `abi runtime.runtimeAbi
      |>.insert `audit runtime.auditVersion |>.insert `codec runtime.codecSha256.digest.hex
      |>.insert `build m.buildKey.digest.hex |>.insert `sha256 m.artifactSha256.digest.hex
       |>.insert `bytes m.artifactBytes
       |>.insertSome `library (m.library.map (attachment (.library ordinal)))
       |>.insertSome `sharedLibrary (m.sharedLibrary.map (attachment (.sharedLibrary ordinal)))
  let format : Nat := if record.variants.any (·.manifest.sharedLibrary.isSome) then 2 else 1
  ppTable <| ({} : Table) |>.insert `format format
    |>.insert `name release.name.value |>.insert `version (toString release.version)
    |>.insert `provenance provenance |>.insert `files files
    |>.insert `dependencies dependencies |>.insert `targets targets

open Lake.Toml in
private def decodeRelease (table : Table) : EDecodeM (Except String ReleaseIndex) := do
  let format : Nat ← table.decode `format
  let name : String ← table.decode `name
  let version : String ← table.decode `version
  let provenance : Table ← table.decode `provenance
  let repository : String ← provenance.decode `repository
  let commit : String ← provenance.decode `commit
  let project : String ← provenance.decode `project
  let moduleName : String ← provenance.decode `module
  let declaration : String ← provenance.decode `declaration
  let files : Table ← table.decode `files
  let intent : String ← files.decode `intent
  let constraints : String ← files.decode `constraints
  let contract : String ← files.decode `contract
  let systemSpec : String ← files.decode `systemSpec
  let source : Option String ← files.decode? `source
  let dependencyTables : Array Table ← table.decode `dependencies
  let targetTables : Array Table ← table.decode `targets
  let deps ← dependencyTables.mapM fun t => do
    let name : String ← t.decode `name
    let version : String ← t.decode `version
    let contract : String ← t.decode `contract
    let policy : String ← t.decode `policy
    let codec : String ← t.decode `codec
    let abi : String ← t.decode `abi
    let audit : String ← t.decode `audit
    return (do
      return ⟨← ReleaseName.parse name, ← VersionRequirement.parse version, ⟨← Digest.check contract⟩,
        ⟨← Digest.check policy⟩, ⟨← Digest.check codec⟩, abi, audit⟩ : Except String Dependency)
  let targets ← targetTables.mapIdxM fun ordinal t => do
    let worker : String ← t.decode `worker
    let target : String ← t.decode `target
    let toolchain : String ← t.decode `toolchain
    let abi : String ← t.decode `abi
    let audit : String ← t.decode `audit
    let codec : String ← t.decode `codec
    let build : String ← t.decode `build
    let sha256 : String ← t.decode `sha256
    let bytes : Nat ← t.decode `bytes
    let attachment (key : Name) (member : Archive.Member) : EDecodeM (Option (Except String NativeLibrary)) := do
      let library : Option Table ← t.decode? key
      library.mapM fun lib => do
        let path : String ← lib.decode `path
        let symbol : String ← lib.decode `symbol
        let leanCommit : String ← lib.decode `leanCommit
        let sha256 : String ← lib.decode `sha256
        let bytes : Nat ← lib.decode `bytes
        return (do
          unless path == member.name do throw "invalid Cell library entry"
          return ⟨symbol, leanCommit, ⟨← Digest.check sha256⟩, bytes⟩)
    let library ← attachment `library (.library ordinal)
    let sharedLibrary ← attachment `sharedLibrary (.sharedLibrary ordinal)
    return fun revision release dependencies source spec => (do
      let runtime : Runtime := ⟨toolchain, target, abi, audit, ⟨← Digest.check codec⟩⟩
      let manifest ← Manifest.checked revision ⟨← Digest.check build⟩ runtime
        ⟨← Digest.check sha256⟩ bytes (some release) dependencies source spec
        (← library.mapM id) (← sharedLibrary.mapM id)
      return ⟨worker, manifest⟩ : Except String ReleaseVariant)
  return do
    unless format == 1 || format == 2 do throw "unsupported Cell release archive format"
    let release : Release := ⟨← ReleaseName.parse name, ← Version.parse version⟩
    let git ← GitSource.check repository commit project moduleName declaration
    let revision : Revision := ⟨⟨← Digest.check intent⟩, ⟨← Digest.check constraints⟩,
      ⟨← Digest.check contract⟩, git⟩
    let dependencies ← deps.toList.mapM id
    let source ← source.mapM (fun text => (fun hash => ⟨hash⟩) <$> Digest.check text)
    let spec := some ⟨← Digest.check systemSpec⟩
    let variants ← targets.mapM fun make => make revision release dependencies source spec
    unless variants.any (·.manifest.sharedLibrary.isSome) == (format == 2) do
      throw "Cell archive format does not match its shared library entries"
    return ⟨release, variants⟩

private def parseRelease (text : String) : IO ReleaseIndex := do
  let table ← (Lake.Toml.loadToml (Lean.Parser.mkInputContext text "manifest.toml")).toIO
    (fun _ => IO.userError "invalid Cell release TOML")
  match decodeRelease table #[] with
  | .ok record _ => IO.ofExcept (record.mapError IO.userError)
  | .error _ errors =>
    throw (IO.userError ("invalid Cell release manifest: " ++
      String.intercalate "; " (errors.toList.map (·.msg))))

private def checkReleaseIndex (record : ReleaseIndex) : IO (Array Variant) := do
  unless 0 < record.variants.size && record.variants.size ≤ Archive.maxVariants do
    throw (IO.userError "Cell release archive requires one to eight targets")
  let mut variants := #[]
  for item in record.variants do
    unless item.worker == (Archive.Member.worker variants.size).name do
      throw (IO.userError "invalid Cell release worker entry")
    let manifest := item.manifest
    let target := manifest.runtime.target
    unless manifest.release == some record.release && manifest.systemSpecSha256.isSome do
      throw (IO.userError "Cell variant must match the release, target and signed system specification")
    if variants.any (fun variant => variant.manifest.runtime.target == target) then
      throw (IO.userError s!"duplicate Cell target: {target}")
    if let some first := variants[0]? then
      unless first.manifest.revision == manifest.revision &&
          first.manifest.dependencies == manifest.dependencies &&
          first.manifest.sourceSha256 == manifest.sourceSha256 &&
          first.manifest.systemSpecSha256 == manifest.systemSpecSha256 do
        throw (IO.userError "Cell variants disagree on the revision, dependencies or shared files")
    variants := variants.push { manifest, pin := ← manifestPin manifest.render }
  return variants

private structure OpenArchive where
  index : Archive.Index
  text : String
  signature : ByteArray
  variants : Array Variant

private def libraryOrdinals (variants : Array Variant) (present : Manifest → Bool) : List Nat :=
  variants.toList.zipIdx.filterMap fun (variant, ordinal) =>
    if present variant.manifest then some ordinal else none

private def openArchive (path keyring : FilePath) : IO OpenArchive := do
  let index ← Archive.openIndex path maxArtifactBytes
  let text ← requireUtf8 (← index.read .manifest (Archive.Member.manifest.limit maxArtifactBytes))
  let signature ← index.read .signature 65536
  verifySignature text signature keyring
  let record ← parseRelease text
  let variants ← checkReleaseIndex record
  index.check variants.size (libraryOrdinals variants (·.library.isSome))
    (variants.any (·.manifest.sourceSha256.isSome)) (libraryOrdinals variants (·.sharedLibrary.isSome))
  return ⟨index, text, signature, variants⟩

/-- Authenticated manifest metadata and its source, before fetching a payload. -/
structure Attested where
  private mk ::
  /-- Signed build record. -/
  manifest : Manifest
  /-- Digest of the exact verified manifest bytes. -/
  pin : Ref .manifest
  /-- Package location that supplied the manifest and signature. -/
  location : Location
  private text : String
  private archive : Option (Archive.Index × Nat)

private def Attested.readMember (package : Attested) (member : Archive.Member) (limit : Nat) :
    IO ByteArray :=
  match package.archive with
  | some (index, _) => index.read member limit
  | none =>
    let name := match member with
      | .worker _ => "worker"
      | .library _ => "libcell.a"
      | .sharedLibrary _ => "libcell.shared"
      | _ => member.name
    package.location.read name limit

private def checkRuntime (manifest : Manifest) (expected : Option Runtime) : IO Unit := do
  if let some expected := expected then
    unless manifest.runtime == expected do throw (IO.userError "incompatible cell runtime or codecs")

private def attestDirectory (pin : Ref .manifest) (keyring : FilePath) (location : Location)
    (expectedRuntime : Option Runtime := none) : IO Attested := do
  let text ← requireUtf8 (← location.read "manifest.json" 65536)
  unless (← manifestPin text) == pin do throw (IO.userError "cell manifest differs from the selected pin")
  let manifest ← parseManifest text
  checkRuntime manifest expectedRuntime
  verifySignature text (← location.read "manifest.asc" 65536) keyring
  return ⟨manifest, pin, location, text, none⟩

private def attest (pin : Ref .manifest) (keyring : FilePath) (location : Location)
    (expectedRuntime : Option Runtime) : IO Attested :=
  match location with
    | .local path => do
      if path.extension == some "cell" && (← path.metadata).type != .dir then do
        let archive ← openArchive path keyring
        let some (variant, ordinal) := archive.variants.toList.zipIdx.find? (fun (v, _) => v.pin == pin)
          | throw (IO.userError "Cell archive has no variant with the selected pin")
        checkRuntime variant.manifest expectedRuntime
        return ⟨variant.manifest, pin, location, "", some (archive.index, ordinal)⟩
      else attestDirectory pin keyring location expectedRuntime
    | .https _ => attestDirectory pin keyring location expectedRuntime

/-- Inspect an exact signed manifest using a project-authorized keyring.
Use `openPackage` on the selected variant to verify its worker before execution. -/
def inspectPackage (pin : Ref .manifest) (keyring : FilePath) (location : Location) : IO Attested :=
  attest pin keyring location none

private def Attested.readRecordBytes (package : Attested) (member : Archive.Member)
    (digest : Digest) : IO ByteArray := do
  let bytes ← package.readMember member (member.limit maxArtifactBytes)
  unless (← Digest.ofBytes bytes) == digest do
    throw (IO.userError s!"cell record {member.name} does not match the manifest")
  return bytes

private def Attested.readRecord (package : Attested) (member : Archive.Member) (digest : Digest) :
    IO Json := do
  let bytes ← package.readRecordBytes member digest
  IO.ofExcept ((Json.parse (← requireUtf8 bytes)).mapError IO.userError)

/-- Read just the authenticated contract without fetching the other authoring records. -/
def Attested.readContract (package : Attested) : IO Json :=
  package.readRecord .contract package.manifest.revision.contractSha256.digest

/-- Read fixed authoring records whose bytes are bound by the authenticated manifest.
    The intent record may carry the natural-language intent, source snapshot and docs.
    Older packages without these attachments remain inspectable by manifest. -/
def Attested.readRecords (package : Attested) : IO Json := do
  let revision := package.manifest.revision
  let records := [
    ("intent", ← package.readRecord .intent revision.intentSha256.digest),
    ("constraints", ← package.readRecord .constraints revision.constraintsSha256.digest),
    ("contract", ← package.readContract)]
  let spec ← package.manifest.systemSpecSha256.mapM fun digest => do
    let type ← requireUtf8 (← package.readRecordBytes .systemSpec digest.digest)
    return ("systemSpec", Json.str type)
  return Json.mkObj (records ++ spec.toList)

/-- Load and verify the optional Lake project tree. Worker admission never
    needs to fetch this attachment. -/
def Attested.readSource (package : Attested) : IO (Option SourceTree) := do
  let expected := package.manifest.sourceSha256
  let attachment ← match package.archive, package.location with
    | some _, _ => expected.mapM fun _ => package.readMember .source SourceTree.maxBytes
    | none, .local dir => (·.map SourceTree.encode) <$> SourceTree.captureOptional (dir / "source")
    | none, .https _ => expected.mapM fun _ => package.readMember .source SourceTree.maxBytes
  match expected, attachment with
  | none, none => return none
  | some digest, some bytes =>
    unless (← Digest.ofBytes bytes) == digest.digest do
      throw (IO.userError "Cell source does not match the manifest")
    some <$> IO.ofExcept ((SourceTree.decode bytes).mapError IO.userError)
  | none, some _ => throw (IO.userError "Cell source is not signed by its manifest")
  | some _, none => throw (IO.userError "Cell source promised by the manifest is missing")

private structure CatalogEntry where
  release : Release
  package : Attested

/-- An immutable catalog of signed native cell variants for one authorized project. -/
structure Catalog where
  private mk ::
  private entries : List CatalogEntry

/-- Start a catalog for one project. Every entry must be authenticated with
that project's trusted compiler keys. -/
def Catalog.empty : Catalog := ⟨[]⟩

/-- Register an authenticated release variant. One cell name and precedence
bind one version and one revision across runtimes. Each full runtime profile
has one manifest pin. Registering the same pin again is idempotent. -/
def Catalog.insert (catalog : Catalog) (package : Attested) : Except String Catalog := do
  let some release := package.manifest.release | throw "cell manifest has no semantic release"
  for previous in catalog.entries do
    if previous.release.name == release.name &&
        previous.release.version.precedence release.version == .eq then
      unless previous.release == release && previous.package.manifest.revision == package.manifest.revision &&
          previous.package.manifest.dependencies == package.manifest.dependencies do
        throw s!"cell release {release} conflicts with the published version, revision, or dependencies"
      if previous.package.manifest.runtime == package.manifest.runtime then
        unless previous.package.pin == package.pin do
          throw s!"cell release {release} already has a different manifest for this runtime"
        return catalog
  return ⟨⟨release, package⟩ :: catalog.entries⟩

/-- The release and compatibility evidence selected independently by the caller. -/
structure ReleaseQuery where
  /-- Cell name in the authorized project's catalog. -/
  name : ReleaseName
  /-- Exact or compatible version. -/
  version : VersionRequirement
  /-- Required target, toolchain, ABI, audit and codec profile. -/
  runtime : Runtime
  /-- The caller's required Lean contract. -/
  contract : Ref .contract
  /-- The approved platform policy. -/
  policy : Ref .policy
  deriving ToJson, FromJson

private def CatalogEntry.matches (entry : CatalogEntry) (query : ReleaseQuery) : Bool :=
  let m := entry.package.manifest
  entry.release.name == query.name && query.version.matches entry.release.version &&
    m.runtime == query.runtime && m.revision.contractSha256 == query.contract &&
    m.revision.constraintsSha256 == query.policy

/-- Resolve the highest matching version with the exact runtime, contract,
and policy. Use `Catalog.lock` to resolve its transitive dependencies. -/
def Catalog.resolve (catalog : Catalog) (query : ReleaseQuery) : Option Attested :=
  let best := catalog.entries.foldl (init := (none : Option CatalogEntry)) fun best entry =>
    if entry.matches query &&
        (best.all fun previous => previous.release.version.precedence entry.release.version == .lt)
    then some entry else best
  best.map (·.package)

-- ── Dependency resolution ────────────────────────────────────────────────────

private def CatalogEntry.requirements (entry : CatalogEntry) : List ReleaseQuery :=
  let manifest := entry.package.manifest
  manifest.dependencies.map fun d => {
    name := d.name, version := d.version, contract := d.contract, policy := d.policy
    runtime := { manifest.runtime with
      codecSha256 := d.codec, runtimeAbi := d.runtimeAbi, auditVersion := d.auditVersion } }

private def findEntry (entries : List CatalogEntry) (name : ReleaseName) : Option CatalogEntry :=
  entries.find? (·.release.name == name)

private theorem remainingDecreases {names : List ReleaseName} {name : ReleaseName}
    (member : name ∈ names) : (names.erase name).length < names.length := by
  rw [List.length_erase_of_mem member]
  have := List.length_pos_of_mem member
  omega

private def visit (entries : List CatalogEntry) (remaining : List ReleaseName)
    (name : ReleaseName) (done : List CatalogEntry) : Except String (List CatalogEntry) := do
  if (findEntry done name).isSome then return done
  if _member : name ∈ remaining then
    let some entry := findEntry entries name | throw s!"cell dependency {name} is missing from the lock"
    let done ← entry.requirements.foldlM (init := done) fun done dependency =>
      visit entries (remaining.erase name) dependency.name done
    return entry :: done
  else
    throw s!"cell dependency {name} is missing or forms a cycle"
termination_by remaining.length
decreasing_by exact remainingDecreases _member

private def requirements (roots : List ReleaseQuery) (entries : List CatalogEntry) : List ReleaseQuery :=
  roots ++ entries.flatMap CatalogEntry.requirements

private def checkConstraint (query : ReleaseQuery) (entry : CatalogEntry) : Except String Unit := do
  unless entry.matches query do
    throw s!"{entry.release} does not satisfy {query.name}@{query.version} with its required runtime, contract, and policy"

private def orderClosure (roots : List ReleaseQuery) (selected : List CatalogEntry) :
    Except String (List CatalogEntry) := do
  for query in requirements roots selected do
    let some entry := findEntry selected query.name | throw s!"cell dependency {query.name} is missing"
    checkConstraint query entry
  let names := selected.map (·.release.name)
  let done ← roots.foldlM (init := []) fun done root => visit selected names root.name done
  unless done.length == selected.length do throw "cell lock contains packages outside the requested closure"
  return done.reverse

private def solve (candidates : List CatalogEntry) (roots : List ReleaseQuery) (remaining : List ReleaseName)
    (selected : List CatalogEntry) : Except String (List CatalogEntry) := do
  let queries := requirements roots selected
  for query in queries do
    if let some entry := findEntry selected query.name then checkConstraint query entry
  let some next := queries.find? (fun query => (findEntry selected query.name).isNone)
    | orderClosure roots selected
  if _member : next.name ∈ remaining then
    let constraints := queries.filter (·.name == next.name)
    let mut error := s!"no variant of {next.name}@{next.version} satisfies the required runtime, contract, and policy"
    for candidate in candidates do
      if constraints.all candidate.matches then
        match solve candidates roots (remaining.erase next.name) (candidate :: selected) with
        | .ok result => return result
        | .error conflict => error := conflict
    throw error
  else
    throw s!"cell dependency {next.name} is missing from the catalog"
termination_by remaining.length
decreasing_by exact remainingDecreases _member

/-- The exact signed package chosen for one release name in a dependency lock. -/
structure LockedPackage where
  /-- Human-readable release identity. -/
  release : Release
  /-- Content address of the complete signed manifest. -/
  pin : Ref .manifest
  deriving DecidableEq, Repr, ToJson, FromJson

/-- A versioned lock for a complete transitive cell closure. The packages
are stored in dependency-first order when written by the resolver. -/
structure Lockfile where
  private mk ::
  /-- One exact manifest pin per release name. -/
  packages : List LockedPackage
  deriving DecidableEq, Repr

instance : ToJson Lockfile := ⟨fun lock => Json.mkObj [
  ("version", toJson (1 : Nat)), ("packages", toJson lock.packages)]⟩

instance : FromJson Lockfile := ⟨fun j => do
  unless (← j.getObjValAs? Nat "version") == 1 do throw "unsupported cell lock version"
  let packages ← j.getObjValAs? (List LockedPackage) "packages"
  let names := packages.map (·.release.name)
  unless !names.isEmpty && names.eraseDups.length == names.length do
    throw "a cell lock must contain at least one package and only one pin per release name"
  return ⟨packages⟩⟩

/-- The content address of the canonical lock JSON, for storing in a checked plan. -/
def Lockfile.pin (lock : Lockfile) : IO (Ref .lock) :=
  return ⟨← Digest.ofBytes (toJson lock).compress.toUTF8⟩

/-- Plan a dependency closure for these authorized roots. Prefer the newest
matching variants, backtrack on conflicts, and give each name one exact pin.
Each dependency must match the platform and the full signed interface. -/
def Catalog.lock (catalog : Catalog) (roots : List ReleaseQuery) : Except String Lockfile := do
  if roots.isEmpty then throw "a cell lock requires at least one root"
  let candidates := catalog.entries.mergeSort fun a b => a.release.version.precedence b.release.version != .lt
  let names := (candidates.map (·.release.name)).eraseDups
  let ordered ← solve candidates roots names []
  return ⟨ordered.map fun entry => ⟨entry.release, entry.package.pin⟩⟩

private def checkFiles (record artifact : FilePath) : IO String := do
  let text ← requireUtf8 (← readFile record 65536)
  let manifest ← parseManifest text
  checkArtifact manifest (← readFile artifact manifest.artifactBytes)
  return text

/-- Check offline compiler output against its manifest. With a signature and
keyring, also check who signed the exact file bytes. Use `openPackage` before
execution, which also requires the caller's manifest pin and runtime. -/
def Manifest.verifyFiles (record artifact : FilePath)
    (signature : Option (FilePath × FilePath) := none) : IO Unit := do
  let text ← checkFiles record artifact
  if let some (file, keyring) := signature then
    verifySignature text (← readFile file 65536) keyring

/-- Sign the exact bytes of a manifest file after checking its worker's
digest. The compiler selecting the key attests the supplied provenance. -/
def Manifest.signFiles (record artifact : FilePath) (fingerprint : String) : IO String := do
  signText (← checkFiles record artifact) fingerprint

/-- Create a manifest for an already checked worker file. -/
def Manifest.makeFromFile (revision : Revision) (inputs : BuildInputs) (runtime : Runtime)
    (worker : FilePath) : IO Manifest := do
  Manifest.make revision inputs runtime (← readFile worker maxArtifactBytes)

/-- Read a checked payload for inspection, regardless of its target. This does not
    grant a handle for execution or admit any dependency closure. -/
def Attested.readWorker (signed : Attested) : IO ByteArray := do
  let ordinal := (signed.archive.map Prod.snd).getD 0
  let bytes ← signed.readMember (.worker ordinal) signed.manifest.artifactBytes
  checkArtifact signed.manifest bytes
  return bytes

private def checkLibrary (library : NativeLibrary) (bytes : ByteArray) : IO Unit := do
  unless bytes.size == library.bytes && hasStaticArchiveHeader bytes &&
      (← Digest.ofBytes bytes) == library.sha256.digest do
    throw (IO.userError "Cell static library does not match the manifest")

/-- Read the selected target's optional signed static library. No code is loaded. -/
def Attested.readNativeLibrary (signed : Attested) : IO (Option (NativeLibrary × ByteArray)) := do
  signed.manifest.library.mapM fun library => do
    let ordinal := (signed.archive.map Prod.snd).getD 0
    let bytes ← signed.readMember (.library ordinal) library.bytes
    checkLibrary library bytes
    return (library, bytes)

private def checkSharedLibrary (library : NativeLibrary) (bytes : ByteArray) : IO Unit := do
  unless bytes.size == library.bytes && hasSharedLibraryHeader bytes &&
      (← Digest.ofBytes bytes) == library.sha256.digest do
    throw (IO.userError "Cell shared library does not match the manifest")

/-- Verify and return the selected target's optional shared library without loading it. -/
def Attested.readSharedLibrary (signed : Attested) : IO (Option (NativeLibrary × ByteArray)) :=
  signed.manifest.sharedLibrary.mapM fun library => do
    let ordinal := (signed.archive.map Prod.snd).getD 0
    let bytes ← signed.readMember (.sharedLibrary ordinal) library.bytes
    checkSharedLibrary library bytes
    return (library, bytes)

private def Attested.sharedFiles (signed : Attested) : IO (List (Archive.Member × ByteArray)) := do
  let revision := signed.manifest.revision
  let some spec := signed.manifest.systemSpecSha256
    | throw (IO.userError "Cell release requires a signed Lean system specification")
  let records ← ([
    (.intent, revision.intentSha256.digest, some "intent"),
    (.constraints, revision.constraintsSha256.digest, none),
    (.contract, revision.contractSha256.digest, some "signature")
  ] : List (Archive.Member × Digest × Option String)).mapM fun (member, digest, field) => do
    let bytes ← signed.readRecordBytes member digest
    let json ← IO.ofExcept ((Json.parse (← requireUtf8 bytes)).mapError IO.userError)
    if let some field := field then
      let value ← IO.ofExcept ((json.getObjValAs? String field).mapError IO.userError)
      unless !value.trimAscii.isEmpty do
        throw (IO.userError s!"Cell {member.name} requires nonempty {field}")
    return (member, bytes)
  let bytes ← signed.readRecordBytes .systemSpec spec.digest
  unless !(← requireUtf8 bytes).trimAscii.isEmpty do
    throw (IO.userError "Cell system specification must be a nonempty Lean type")
  return records ++ [(.systemSpec, bytes)]

/-- Verify the selected worker and, when provided, its signed authoring files
    and optional Lake sources. -/
def Attested.verifyPayload (signed : Attested) : IO Nat := do
  let worker ← signed.readWorker
  if signed.manifest.systemSpecSha256.isSome then discard signed.sharedFiles
  discard signed.readSource
  discard signed.readNativeLibrary
  discard signed.readSharedLibrary
  return worker.size

/-- Package one release with one or more distinct signed target variants.
    The first input directory supplies the common records and optional
    `source/`. Other variants must attest to the same metadata and sources.
    The trusted compiler key signs the final archive manifest. -/
def packArchive (keyring : FilePath) (fingerprint : String) (destination : FilePath)
    (inputs : List (Ref .manifest × FilePath)) : IO Unit := do
  unless destination.extension == some "cell" do throw (IO.userError "Cell output must end in .cell")
  unless inputs.length ≤ Archive.maxVariants do throw (IO.userError "too many Cell targets")
  let packages ← inputs.mapM fun (pin, path) => attestDirectory pin keyring (.local path)
  let first :: _ := packages | throw (IO.userError "provide at least one signed Cell variant")
  let some release := first.manifest.release | throw (IO.userError "Cell archive requires a named release")
  unless packages.all (fun package => package.text == package.manifest.render) do
    throw (IO.userError "Cell archive inputs must use the exact canonical Manifest.render bytes")
  let variants := packages.toArray.mapIdx fun i p =>
    {worker := (Archive.Member.worker i).name, manifest := p.manifest}
  let record : ReleaseIndex := {release, variants}
  let checked ← checkReleaseIndex record
  let text := renderRelease record first.manifest
  unless text.utf8ByteSize ≤ Archive.Member.manifest.limit maxArtifactBytes do
    throw (IO.userError "Cell release manifest exceeds 4 MiB")
  let common ← first.sharedFiles
  let tree ← first.readSource
  let signature ← signText text fingerprint
  verifySignature text signature.toUTF8 keyring
  Archive.publish destination fun stage => do
    let directory := stage / "package"
    IO.FS.createDir directory
    IO.FS.createDir (directory / "workers")
    let libraries := libraryOrdinals checked (·.library.isSome)
    let sharedLibraries := libraryOrdinals checked (·.sharedLibrary.isSome)
    unless libraries.isEmpty && sharedLibraries.isEmpty do IO.FS.createDir (directory / "lib")
    for (member, bytes) in common do IO.FS.writeBinFile (directory / member.name) bytes
    if let some tree := tree then
      IO.FS.writeBinFile (directory / Archive.Member.source.name) tree.encode
    for (package, ordinal) in packages.zipIdx do
      IO.FS.writeBinFile (directory / (Archive.Member.worker ordinal).name) (← package.readWorker)
      if let some (_, bytes) ← package.readNativeLibrary then
        IO.FS.writeBinFile (directory / (Archive.Member.library ordinal).name) bytes
      if let some (_, bytes) ← package.readSharedLibrary then
        IO.FS.writeBinFile (directory / (Archive.Member.sharedLibrary ordinal).name) bytes
    IO.FS.writeFile (directory / Archive.Member.manifest.name) text
    IO.FS.writeFile (directory / Archive.Member.signature.name) signature
    Archive.write stage directory packages.length libraries tree.isSome sharedLibraries

/-- Verify every artifact in the pinned release archive and unpack the
    shared records, worker files and optional Lake project in a new directory. -/
def unpackArchive (pin : Ref .manifest) (keyring source destination : FilePath) : IO Unit := do
  let archive ← openArchive source keyring
  let some (variant, ordinal) := archive.variants.toList.zipIdx.find? (fun (v, _) => v.pin == pin)
    | throw (IO.userError "Cell archive has no variant with the selected pin")
  let selected : Attested := ⟨variant.manifest, pin, .local source, "",
    some (archive.index, ordinal)⟩
  let common ← selected.sharedFiles
  let tree ← selected.readSource
  Archive.publish destination fun stage => do
    let directory := stage / "package"
    IO.FS.createDir directory
    IO.FS.createDir (directory / "workers")
    if archive.variants.any (fun v => v.manifest.library.isSome || v.manifest.sharedLibrary.isSome) then
      IO.FS.createDir (directory / "lib")
    IO.FS.writeFile (directory / Archive.Member.manifest.name) archive.text
    IO.FS.writeBinFile (directory / Archive.Member.signature.name) archive.signature
    for (member, bytes) in common do IO.FS.writeBinFile (directory / member.name) bytes
    for (variant, ordinal) in archive.variants.toList.zipIdx do
      let member := Archive.Member.worker ordinal
      let bytes ← archive.index.read member variant.manifest.artifactBytes
      checkArtifact variant.manifest bytes
      IO.FS.writeBinFile (directory / member.name) bytes
      if let some library := variant.manifest.library then
        let member := Archive.Member.library ordinal
        let bytes ← archive.index.read member library.bytes
        checkLibrary library bytes
        IO.FS.writeBinFile (directory / member.name) bytes
      if let some library := variant.manifest.sharedLibrary then
        let member := Archive.Member.sharedLibrary ordinal
        let bytes ← archive.index.read member library.bytes
        checkSharedLibrary library bytes
        IO.FS.writeBinFile (directory / member.name) bytes
    if let some tree := tree then tree.writeFiles (directory / "source")
    return directory

private def loadWorker (signed : Attested) : IO Verified := do
  return ⟨signed.manifest, signed.pin, ← signed.readWorker⟩

/-- Admit a single worker with fixed files `manifest.json`, `manifest.asc` and
`worker`. Packages with dependencies require an admitted lock. Local reads
and HTTPS downloads have the same byte limits. -/
def openPackage (admission : Admission) (location : Location) : IO Verified := do
  let signed ← attest admission.pin admission.keyring location (some admission.runtime)
  unless signed.manifest.dependencies.isEmpty do throw (IO.userError "cell package requires a dependency lock")
  loadWorker signed

/-- A locked closure with all manifest signatures, dependency constraints,
and worker bytes checked. -/
structure AdmittedLock where
  private mk ::
  /-- Exact plan identity that was checked. -/
  pin : Ref .lock
  private workers : List (ReleaseName × Verified)

/-- Replay a checked plan without resolving versions. Verify the complete
closure before exposing workers. The caller supplies the exact lock pin, root
requirements, project keyring and package locations. Identical worker bytes
are shared within the closure and count once against `maxWorkerBytes`. -/
def Lockfile.admit (lock : Lockfile) (pin : Ref .lock) (roots : List ReleaseQuery) (keyring : FilePath)
    (locate : Ref .manifest → IO Location) (maxWorkerBytes : Nat := 512 * 1024 * 1024) :
    IO AdmittedLock := do
  if roots.isEmpty then throw (IO.userError "a cell lock requires at least one root")
  unless (← lock.pin) == pin do throw (IO.userError "cell lock differs from the selected pin")
  let entries ← lock.packages.mapM fun package => do
    let attested ← inspectPackage package.pin keyring (← locate package.pin)
    unless attested.manifest.release == some package.release do
      throw (IO.userError s!"signed release does not match locked package {package.release}")
    return { release := package.release, package := attested : CatalogEntry }
  let ordered ← IO.ofExcept ((orderClosure roots entries).mapError IO.userError)
  let mut workers := []
  let mut artifacts : List (Ref .artifact × ByteArray) := []
  let mut remaining := maxWorkerBytes
  for entry in ordered do
    let signed := entry.package
    let manifest := signed.manifest
    if let some bytes := artifacts.lookup manifest.artifactSha256 then
      unless bytes.size == manifest.artifactBytes do
        throw (IO.userError "cell manifests disagree about the size of the same worker")
      workers := (entry.release.name, ⟨manifest, signed.pin, bytes⟩) :: workers
    else
      unless manifest.artifactBytes ≤ remaining do
        throw (IO.userError "cell closure exceeds the worker byte limit")
      let worker ← loadWorker signed
      artifacts := (manifest.artifactSha256, worker.artifact) :: artifacts
      remaining := remaining - manifest.artifactBytes
      workers := (entry.release.name, worker) :: workers
  return ⟨pin, workers⟩

/-- Retrieve the verified worker for a name in an admitted closure. -/
def AdmittedLock.openPackage (closure : AdmittedLock) (name : ReleaseName) : IO Verified := do
  let some worker := closure.workers.lookup name
    | throw (IO.userError s!"{name} is outside the admitted cell closure")
  return worker

/-- A Lean signature, including an input-indexed result and the permitted effect row. -/
structure Signature where
  /-- Ordered call arguments, represented by a single Lean type. -/
  Input : Type
  /-- Result type at the given input. -/
  Output : Input → Type
  /-- Effects a compiled implementation may request. -/
  effects : List (Type → Type)

/-- Type of the implementation the producer must check. -/
def Signature.Run (s : Signature) : Type 1 :=
  (input : s.Input) → Control.Monad.Effect.Eff s.effects (s.Output input)

/-- A semantic contract for a cell. The call shape determines the payload
    types and permitted effects. A precondition selects valid inputs, and a
    postcondition relates each successful result to its particular input. -/
structure Contract where
  /-- Input and indexed result types before applying the semantic predicates. -/
  shape : Signature
  /-- The proposition a caller must establish before executing the cell. -/
  Requires : shape.Input → Prop := fun _ => True
  /-- The proposition every returned value must satisfy at this input. -/
  Ensures : (input : shape.Input) → shape.Output input → Prop := fun _ _ => True

/-- An input carrying evidence that the cell may be called with it. -/
abbrev Contract.Input (contract : Contract) : Type :=
  { input : contract.shape.Input // contract.Requires input }

/-- A result at the admitted input, carrying its postcondition proof. -/
abbrev Contract.Output (contract : Contract) (input : contract.Input) : Type :=
  { result : contract.shape.Output input.val // contract.Ensures input.val result }

/-- Interpret the contract as a callable signature with the same effect row.
    Standard typed codecs can reconstruct the witnesses during decoding. -/
abbrev Contract.signature (contract : Contract) : Signature where
  Input := contract.Input
  Output := contract.Output
  effects := contract.shape.effects

/-- Implementations consume an admitted input and prove the guarantee for
    every result they return through the declared effects. -/
abbrev Contract.Run (contract : Contract) : Type 1 :=
  contract.signature.Run

/-- The caller and compiler agree on a versioned wire adapter. The result
decoder checks a result against the same input sent to the worker. -/
structure Codecs (sig : Signature) where
  /-- Pinned formal signature and effect contract. -/
  contract : Ref .contract
  /-- Pinned codec definition identity. -/
  id : Ref .codec
  /-- Encode call arguments in declaration order. -/
  encodeInput : sig.Input → List Json
  /-- Decode arguments at the execution boundary. -/
  decodeInput : List Json → Except String sig.Input
  /-- Encode the typed result on the worker. -/
  encodeOutput : (input : sig.Input) → sig.Output input → Json
  /-- Decode a result while reconstructing any input-dependent witness. -/
  decodeOutput : (input : sig.Input) → Json → Except String (sig.Output input)

/-- A positional argument adapter with a fixed, type-checked JSON arity. -/
structure ArgumentCodec (α : Type) where
  /-- Number of JSON arguments representing one typed input. -/
  arity : Nat
  /-- Encode the input into exactly `arity` values. -/
  encode : α → Vector Json arity
  /-- Decode a vector of the declared arity. -/
  decode : Vector Json arity → Except String α

/-- Represent `Unit` as a call with no arguments. -/
def ArgumentCodec.none : ArgumentCodec Unit where
  arity := 0
  encode _ := #v[]
  decode _ := .ok ()

/-- Represent a standard Lean value as one positional argument. Lists,
    arrays, and structures remain single values at this boundary. -/
def ArgumentCodec.one (α : Type) [ToJson α] [FromJson α] : ArgumentCodec α where
  arity := 1
  encode value := #v[toJson value]
  decode values := fromJson? values[0]

/-- Concatenate two argument layouts in order. Nesting supports larger tuples. -/
def ArgumentCodec.pair (left : ArgumentCodec α) (right : ArgumentCodec β) : ArgumentCodec (α × β) where
  arity := left.arity + right.arity
  encode input := (left.encode input.1).append (right.encode input.2)
  decode values := do
    let first ← left.decode ((values.take left.arity).cast (Nat.min_eq_left (Nat.le_add_right _ _)))
    let second ← right.decode ((values.drop left.arity).cast (by simp))
    return (first, second)

/-- Reuse an argument layout for a refined input. The supplied validator
    establishes the input predicate after decoding the underlying value. -/
def ArgumentCodec.refine (codec : ArgumentCodec α) (validate : (value : α) → Except String (PLift (p value))) :
    ArgumentCodec (Subtype p) where
  arity := codec.arity
  encode input := codec.encode input.val
  decode args := do
    let value ← codec.decode args
    let proof ← validate value
    return ⟨value, proof.down⟩

/-- Use a fixed-width positional adapter and an input-indexed result codec.
    The result decoder can reconstruct proofs using the original input. -/
def Codecs.withArguments (contract : Ref .contract) (id : Ref .codec) (arguments : ArgumentCodec sig.Input)
    (encodeOutput : (input : sig.Input) → sig.Output input → Json)
    (decodeOutput : (input : sig.Input) → Json → Except String (sig.Output input)) : Codecs sig where
  contract
  id
  encodeInput input := (arguments.encode input).toArray.toList
  decodeInput values := do
    let items := values.toArray
    if same : items.size = arguments.arity then arguments.decode ⟨items, same⟩
    else throw s!"expected {arguments.arity} positional arguments"
  encodeOutput
  decodeOutput

/-- Use Lean's standard JSON instances for the result of a nondependent
    signature. The supplied positional adapter controls the input layout. -/
def Codecs.ofJson {α β : Type} [ToJson β] [FromJson β] {effects : List (Type → Type)}
    (contract : Ref .contract) (id : Ref .codec) (arguments : ArgumentCodec α) :
    Codecs ⟨α, fun _ => β, effects⟩ :=
  Codecs.withArguments contract id arguments (fun _ => toJson) (fun _ => fromJson?)

/-- Turn an already elaborated implementation into a wire handler. An
executor supplies the effect interpreter separately for each invocation. -/
def Codecs.handler (codecs : Codecs sig) (implementation : sig.Run)
    (interpret : {α : Type} → Control.Monad.Effect.Eff sig.effects α → IO (Except String α))
    (args : List Json) : IO (Except String Json) := do
  match codecs.decodeInput args with
  | .error err => return .error err
  | .ok input => return (← interpret (implementation input)).map (codecs.encodeOutput input)

private opaque localAccess : {p : Prop // p} := ⟨True, trivial⟩

private structure LocalState (sig : Signature) where
  worker : System.Worker.Worker
  codecs : Codecs sig
  nextId : IO.Ref Nat

/-- A program over a private local worker with a bound Lean signature. -/
abbrev Local (sig : Signature) := Owned localAccess.val (LocalState sig)

/-- Call an open precompiled local worker, decoding its result at `input`. -/
def Local.call (input : sig.Input) (timeoutMillis : Nat := 30000) :
    Local sig .open_ .open_ (Except String (sig.Output input)) :=
  Owned.use localAccess.property fun state => do
    let id ← state.nextId.modifyGet fun n => (n, n + 1)
    let request := Worker.Rpc.request id (state.codecs.encodeInput input)
    let line ← IO.ofExcept ((System.Worker.Line.check request).mapError IO.userError)
    return Worker.Rpc.reply id (← state.worker.call line timeoutMillis) >>= state.codecs.decodeOutput input

private def Verified.checkCodecs (worker : Verified) (codecs : Codecs sig) : IO Unit :=
  unless codecs.contract == worker.manifest.revision.contractSha256 &&
      codecs.id == worker.manifest.runtime.codecSha256 do
    throw (IO.userError "the Lean contract or codecs do not match the cell")

private def Verified.withWorker [Monad m] [MonadFinally m] [MonadLiftT IO m]
    (package : Verified) (use : System.Worker.Worker → m α) : m α := do
  IO.FS.withTempDir fun dir => do
    let worker ← (do
      let executable := dir / "worker"
      IO.FS.writeBinFile executable package.artifact
      let mode ← Process.run "chmod" #["0700", executable.toString] 5000
      unless mode.ok do throw (IO.userError "could not set cell worker permissions")
      System.Worker.spawn "/usr/bin/env" #["-i", executable.toString] : IO _)
    try use worker finally worker.stop

/-- Give a host a scoped positional JSON call into a precompiled, admitted worker.
    Use `runLocal` when the caller can additionally check a typed codec bundle. -/
def Verified.withJsonCall [Monad m] [MonadFinally m] [MonadLiftT IO m] (package : Verified)
    (use : (List Json → IO (Except String Json)) → m α) (timeoutMillis : Nat := 30000) : m α := do
  package.withWorker fun worker => do
    let next ← (IO.mkRef (0 : Nat) : IO _)
    use fun args => do
      let id ← next.modifyGet fun n => (n, n + 1)
      let line ← IO.ofExcept ((System.Worker.Line.check (Worker.Rpc.request id args)).mapError IO.userError)
      return Worker.Rpc.reply id (← worker.call line timeoutMillis)

/-- Use a scoped dependent call in a host's graph or request handler. The
    worker and codecs are pinned together and the result decoder receives the
    exact input used for the call. -/
def Verified.withTypedCall (package : Verified) (codecs : Codecs sig)
    (use : ((input : sig.Input) → IO (Except String (sig.Output input))) → IO α) : IO α := do
  package.checkCodecs codecs
  package.withJsonCall fun call =>
    use fun input => do
      let result ← call (codecs.encodeInput input)
      return result >>= codecs.decodeOutput input

/-- Run several typed calls on one worker process. Stage the verified bytes in
the host's private temporary directory. Each run owns and reaps its process. -/
def Verified.runLocal (package : Verified) (codecs : Codecs sig) (action : Local sig .open_ post α) : IO α := do
  package.checkCodecs codecs
  package.withWorker fun worker =>
    Owned.run localAccess.property
      (do return ⟨worker, codecs, ← IO.mkRef 0⟩) (fun _ => pure ()) action

/-- An admitted worker already checked against a specific Lean signature's codecs. -/
structure Loaded (sig : Signature) where
  private mk ::
  private package : Verified
  private codecs : Codecs sig

/-- Check the signature and codec identities before handing out a typed worker. -/
def Verified.bind (package : Verified) (codecs : Codecs sig) : IO (Loaded sig) := do
  package.checkCodecs codecs
  return ⟨package, codecs⟩

/-- Run a scoped typed call program on the worker retained at admission. -/
def Loaded.run (loaded : Loaded sig) (action : Local sig .open_ post α) : IO α :=
  loaded.package.runLocal loaded.codecs action

/-- Version of the pinned remote worker envelope. -/
def wireVersion : Nat := 1

private def wirePin (pin : Ref .manifest) : Json :=
  Json.mkObj [("version", toJson wireVersion), ("pin", toJson pin)]

/-- Serve a pinned call using the actual loaded cell's pin. The supplied
executor obtains its own invocation context and interprets effects. -/
def dispatch (loaded : Ref .manifest) (args : List Json)
    (call : List Json → IO (Except String Json)) : IO (Except String Json) := do
  match args with
  | header :: rest =>
    if header == wirePin loaded then
      return (← call rest).map fun value => Json.mkObj [("cell", header), ("value", value)]
    else return .error "cell pin or wire version mismatch"
  | [] => return .error "missing cell pin"

/-- Call a trusted HTTPS worker's `/call` endpoint. The response must identify
the same cell and wire version before dependent result decoding. -/
def Verified.callHttp (package : Verified) (url : HttpsBase) (codecs : Codecs sig)
    (input : sig.Input) : IO (Except String (sig.Output input)) := do
  package.checkCodecs codecs
  let header := wirePin package.pin
  let request := Worker.Rpc.request 0 (header :: codecs.encodeInput input)
  unless request.utf8ByteSize ≤ 64 * 1024 * 1024 do
    throw (IO.userError "cell request exceeds 64 MiB")
  IO.FS.withTempDir fun dir => do
    let body := dir / "request.json"
    IO.FS.writeFile body request
    let response ← requireUtf8 (← download url "call" (64 * 1024 * 1024) (some body))
    return (Worker.Rpc.reply 0 response) >>= fun j => do
      unless (← j.getObjVal? "cell") == header do throw "cell response pin or wire version mismatch"
      codecs.decodeOutput input (← j.getObjVal? "value")

end System.Cell
