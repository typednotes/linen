/- Read-only operations at one host-selected directory. -/
import Linen.Control.Monad.Effect

namespace Control.Monad.Effect.FileSystem

/-- Independent permission to enumerate names and inspect entry metadata. -/
structure DirectoryAccess where
  /-- Enumerate immediate entry names. -/
  canList : Bool := false
  /-- Inspect metadata without opening the file. -/
  canStat : Bool := false
  /-- Exact names visible to the effect. `none` covers all immediate entries. -/
  names : Option (List String) := none

/-- The permission covers this name, which must be a single path component. -/
def DirectoryAccess.allows (access : DirectoryAccess) (name : String) : Bool :=
  !name.isEmpty && name != "." && name != ".." &&
    !name.any (fun c => c == '/' || c == '\\' || c.toNat == 0) &&
    (access.names.map (·.contains name)).getD true

namespace CurrentDirectory

/-- Metadata for one immediate directory entry. For a symbolic link these
    are the link's own properties. -/
structure Entry where
  /-- The entry's base name. -/
  name : String
  /-- The entry's file type. -/
  kind : IO.FS.FileType
  /-- Byte size reported by the filesystem. -/
  sizeBytes : Nat
  deriving BEq, Repr

end CurrentDirectory

/-- Inspect one directory without reading file contents, following symbolic
    links, or accepting caller-supplied paths. -/
inductive Directory (access : DirectoryAccess) : Type → Type where
  /-- Enumerate the authorized names. -/
  | enumerate (allowed : access.canList = true) : Directory access (Array String)
  /-- Inspect an independently authorized name. Missing entries return none. -/
  | inspect (name : String) (allowed : access.canStat = true)
      (inScope : access.allows name = true) : Directory access (Option CurrentDirectory.Entry)

/-- List names under the specified directory capability. -/
def Directory.list {effs : List (Type → Type)} (access : DirectoryAccess)
    [Data.OpenUnion.Member (Directory access) effs]
    (allowed : access.canList = true := by decide) : Eff effs (Array String) :=
  send (Directory.enumerate allowed)

/-- Stat an immediate entry under the specified directory capability. -/
def Directory.stat {effs : List (Type → Type)} (access : DirectoryAccess)
    [Data.OpenUnion.Member (Directory access) effs] (name : String)
    (allowed : access.canStat = true := by decide)
    (inScope : access.allows name = true := by decide) : Eff effs (Option CurrentDirectory.Entry) :=
  send (Directory.inspect name allowed inScope)

private def metadata (path : System.FilePath) (name : String) : IO (Option CurrentDirectory.Entry) := do
  match ← path.symlinkMetadata.toBaseIO with
  | .ok info => return some ⟨name, info.type, info.byteSize.toNat⟩
  | .error (.noFileOrDirectory ..) => return none
  | .error error => throw error

/-- Interpret the permitted operations relative to a trusted directory. -/
def Directory.runAt {access : DirectoryAccess} (directory : System.FilePath) {α : Type} :
    Eff [Directory access] α → IO α :=
  interpretM fun
    | .enumerate _ => do
      return (← directory.readDir).filterMap fun entry =>
        if access.allows entry.fileName then some entry.fileName else none
    | .inspect name _ _ => metadata (directory / name) name

/-- Standalone read-only access to names and metadata in the current directory. -/
abbrev CurrentDirectory := Directory (⟨true, true, none⟩ : DirectoryAccess)

namespace CurrentDirectory

/-- List immediate entries with their metadata. Skip entries removed while the
    directory is being scanned. -/
def entries {effs : List (Type → Type)} [Data.OpenUnion.Member CurrentDirectory effs] :
    Eff effs (Array Entry) := do
  let access : DirectoryAccess := ⟨true, true, none⟩
  let mut result := #[]
  for name in ← Directory.list access do
    if valid : access.allows name = true then
      if let some entry ← Directory.stat access name (inScope := valid) then
        result := result.push entry
  return result

/-- Run a current-directory computation at a directory selected by the host. -/
def runAt (directory : System.FilePath) {α : Type} : Eff [CurrentDirectory] α → IO α :=
  Directory.runAt directory

end CurrentDirectory
end Control.Monad.Effect.FileSystem
