/- Linen owns the reusable source layout and JSON-RPC wrapper for standalone cells. -/
import Lake.Load.Manifest
import Linen.System.GitFn.Descriptor

namespace System.Cell.Project

open Lean (toJson)

/-- The selected Lean toolchain and exact Linen revision for a new project. -/
structure Config where
  toolchain : String
  linenRevision : GitFn.CommitSha

/-- Parse operator-selected inputs before rendering a project. -/
def Config.check (toolchain revision : String) : Except String Config := do
  if toolchain.isEmpty || toolchain.any (fun (c : Char) => c.toNat ≤ 32 || 127 ≤ c.toNat) then
    throw "expected a Lean toolchain name on one line"
  match GitFn.CommitSha.ofString? revision with
  | some linenRevision => return {toolchain, linenRevision}
  | none => throw "expected a full Linen Git commit"

/-- One project-relative source file and its complete UTF-8 content. -/
structure File where
  path : String
  content : String
  deriving DecidableEq, Repr

/-- The task-specific source modules read by the standard wrapper. -/
structure Sources where
  contract : String
  implementation : String
  deriving Lean.FromJson

/-- Render task-specific source files at their standard paths. -/
def Sources.files (sources : Sources) : Array File :=
  #[⟨"Cell/Contract.lean", sources.contract⟩, ⟨"Cell/Implementation.lean", sources.implementation⟩]

/-- The Lake target for the standard worker executable. -/
def target : String := "cell-worker"

private def worker : String := r#"import Linen.System.Cell
import Cell.Implementation
import Lean.Data.JsonRpc

open Lean (Json fromJson? toJson)
open Lean.JsonRpc (Message)
open Control.Monad.Effect

private def reply (call : List Json → IO (Except String Json)) (line : String) : IO (Option Message) := do
  match (Json.parse line >>= fromJson? : Except String Message) with
  | .error error => return some (.responseError .null .parseError error none)
  | .ok (.request id "call" (some (.arr args))) =>
    match ← call args.toList with
    | .ok value => return some (.response id value)
    | .error error => return some (.responseError id .invalidParams error none)
  | .ok (.request id "call" _) => return some (.responseError id .invalidParams "expected positional arguments" none)
  | .ok (.request id _ _) => return some (.responseError id .methodNotFound "expected call" none)
  | .ok _ => return none

/-- Serve the typed cell on stdin/stdout, with one JSON-RPC message per line. -/
def main : IO Unit := do
  let call := (← Cell.codecs).handler Cell.run (fun computation => pure (.ok computation.run))
  let stdin ← IO.getStdin
  let stdout ← IO.getStdout
  repeat
    let line ← stdin.getLine
    if line.isEmpty then break
    if let some response ← reply call line then
      stdout.putStrLn (toJson response).compress
      stdout.flush
"#

private def Config.files (cfg : Config) : Array File := Id.run do
  let rev := cfg.linenRevision.hex
  let url := "https://github.com/typednotes/linen"
  let manifest : Lake.Manifest := {
    name := `cell, lakeDir := Lake.defaultLakeDir, packagesDir? := some Lake.defaultPackagesDir
    fixedToolchain := false
    packages := #[{
      name := `linen
      inherited := false
      configFile := Lake.defaultLeanConfigFile
      manifestFile? := some Lake.defaultManifestFile
      src := .git url rev (some rev) none }] }
  let lakefile := s!"name = \"cell\"\ndefaultTargets = [\"{target}\"]\n" ++
    "leanOptions = { warningAsError = true }\n\n" ++
    s!"[[require]]\nname = \"linen\"\ngit = \"{url}\"\nrev = \"{rev}\"\n\n" ++
    "[[lean_lib]]\nname = \"Cell\"\nroots = [\"Cell.Contract\", \"Cell.Implementation\"]\n\n" ++
    s!"[[lean_exe]]\nname = \"{target}\"\nroot = \"Main\"\n"
  return #[⟨"lakefile.toml", lakefile⟩, ⟨"lean-toolchain", cfg.toolchain ++ "\n"⟩,
    ⟨"lake-manifest.json", (toJson manifest).pretty ++ "\n"⟩, ⟨"Main.lean", worker⟩,
    ⟨".gitignore", ".lake/\n"⟩]

/-- Plan a standalone cell scaffold. The host supplies reads scoped to its
    project and applies the returned edits only after the plan succeeds.
    Repeating the operation on the same scaffold returns no edits. -/
def scaffold [Monad m] (cfg : Config) (read : String → m (Option String)) :
    ExceptT String m (Array File) := do
  if (← read "lakefile.lean").isSome then throw "lakefile.lean already exists"
  let mut edits := #[]
  for file in cfg.files do
    match ← read file.path with
    | none => edits := edits.push file
    | some existing =>
      if file.path == ".gitignore" then
        unless (existing.trimAsciiEnd.toString.splitOn "\n").getLast? == some ".lake/" do
          let separator := if existing.isEmpty || existing.endsWith "\n" then "" else "\n"
          edits := edits.push {file with content := existing ++ separator ++ file.content}
      else unless file.content == existing do
        throw s!"{file.path} already exists with different contents"
  return edits

/-- The authoring interfaces required by the standard effect-free worker. -/
def authoringGuide : String :=
  "In Cell/Contract.lean import Linen.System.Cell directly. " ++
  "Define abbrev Cell.signature : System.Cell.Signature with fields Input (type), " ++
  "Output (input-indexed type), and effects := []. " ++
  "Define Cell.codecs : IO (System.Cell.Codecs Cell.signature) with fields contract and id " ++
  "(typed refs wrapping the digests returned by Digest.ofBytes in IO), " ++
  "encodeInput (input to List Lean.Json), decodeInput (List Lean.Json to Except String input), " ++
  "encodeOutput (input and result to Lean.Json), and decodeOutput (input and Lean.Json to Except String result). " ++
  "In Cell/Implementation.lean, import Cell.Contract and define Cell.run : Cell.signature.Run " ++
  "as a function from the typed input to Eff [] of the result."

end System.Cell.Project
