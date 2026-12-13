/- Linen owns the reusable source layout and JSON-RPC wrapper for standalone cells. -/
import Lean.Data.Json
import Linen.System.Git.Commit

namespace System.Cell.Project

open Lean (Json)

/-- The selected Lean toolchain and exact Linen revision for a new project. -/
structure Config where
  toolchain : String
  linenRevision : Git.CommitSha

/-- Parse operator-selected inputs before rendering a project. -/
def Config.check (toolchain revision : String) : Except String Config := do
  if toolchain.isEmpty || toolchain.any (fun (c : Char) => c.toNat ≤ 32 || 127 ≤ c.toNat) then
    throw "expected a Lean toolchain name on one line"
  match Git.CommitSha.ofString? revision with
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

/-- Freeze a caller's Lean module as the contract. A bare Cell.signature is
    promoted to a semantic contract with the default predicates. -/
def providedContract (source : String) : File :=
  ⟨"Cell/Contract.lean", source ++ r#"

open Lean Elab Command in
run_cmd do
  unless (← getEnv).contains `Cell.spec do
    let spec := mkIdent `_root_.Cell.spec
    elabCommand (← `(abbrev $spec : System.Cell.Contract := { shape := _root_.Cell.signature }))
"#⟩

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
    try
      match ← call args.toList with
      | .ok value => return some (.response id value)
      | .error error => return some (.responseError id .invalidParams error none)
    catch error =>
      return some (.responseError id .internalError (toString error) none)
  | .ok (.request id "call" _) => return some (.responseError id .invalidParams "expected positional arguments" none)
  | .ok (.request id _ _) => return some (.responseError id .methodNotFound "expected call" none)
  | .ok _ => return none

/-- Serve the typed cell on stdin/stdout, with one JSON-RPC message per line. -/
def main : IO Unit := do
  let call := (← Cell.codecs).handler Cell.run (by
    first
    | exact System.Cell.Standalone.interpret
    | exact fun computation => pure (.ok computation.run))
  let stdin ← IO.getStdin
  let stdout ← IO.getStdout
  repeat
    let line ← stdin.getLine
    if line.isEmpty then break
    if let some response ← reply call line then
      stdout.putStrLn (toJson response).compress
      stdout.flush
"#

-- This template is the direct output of `lake update linen` for the one-dependency
-- project below. Editing its pin keeps authoring usable by native consumers that
-- link Lean and Linen without Lake's shared library.
private def manifestTemplate : String := include_str "Project/lake-manifest.json"

private def Config.files (cfg : Config) : Except String (Array File) := do
  let rev := cfg.linenRevision.hex
  let template ← Json.parse manifestTemplate
  let [package] ← template.getObjValAs? (List Json) "packages"
    | throw "expected exactly one package in the cell Lake manifest template"
  let url ← package.getObjValAs? String "url"
  let package := (package.setObjVal! "rev" (.str rev)).setObjVal! "inputRev" (.str rev)
  let manifest := template.setObjVal! "packages" (.arr #[package])
  let lakefile := s!"name = \"cell\"\ndefaultTargets = [\"{target}\"]\n" ++
    "leanOptions = { warningAsError = true }\n\n" ++
    s!"[[require]]\nname = \"linen\"\ngit = \"{url}\"\nrev = \"{rev}\"\n\n" ++
    "[[lean_lib]]\nname = \"Cell\"\nroots = [\"Cell.Contract\", \"Cell.Implementation\"]\n\n" ++
    s!"[[lean_exe]]\nname = \"{target}\"\nroot = \"Main\"\n"
  return #[⟨"lakefile.toml", lakefile⟩, ⟨"lean-toolchain", cfg.toolchain ++ "\n"⟩,
    ⟨"lake-manifest.json", manifest.pretty ++ "\n"⟩, ⟨"Main.lean", worker⟩,
    ⟨".gitignore", ".lake/\n"⟩]

/-- Plan a standalone cell scaffold. The host supplies reads scoped to its
    project and applies the returned edits only after the plan succeeds.
    Repeating the operation on the same scaffold returns no edits. -/
def scaffold [Monad m] (cfg : Config) (read : String → m (Option String)) :
    ExceptT String m (Array File) := do
  if (← read "lakefile.lean").isSome then throw "lakefile.lean already exists"
  let mut edits := #[]
  let files ← (monadLift cfg.files : ExceptT String m (Array File))
  for file in files do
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

/-- The authoring interfaces and effect rows supported by the standard worker. -/
def authoringGuide : String :=
  "In Cell/Contract.lean import Linen.System.Cell and open System.Cell. " ++
  "Define Cell.signature : Signature with Lean domain types Input and input-indexed Output. " ++
  "Use effects := [] for a pure cell. For the worker's current-directory metadata, " ++
  "open Control.Monad.Effect.FileSystem and use effects := [CurrentDirectory]. " ++
  "CurrentDirectory.entries returns an array with fields name : String, kind : IO.FS.FileType, and sizeBytes : Nat. " ++
  "Use entry.kind == .file for regular files. This effect applies to immediate entries, including names with spaces, and does not follow symlinks. " ++
  "Use effects := [Control.Monad.Effect.Random] for bounded draws with Random.index. " ++
  "The worker supplies the interpreter for these rows. " ++
  "For an indefinite stream, use Control.Observable.Step with a required next deadline. " ++
  "The positional codec takes the caller's arguments, a monotonic clock (Nat), then " ++
  "Control.Observable.Cursor; the Linen CLI follow-local drives the calls. " ++
  "For preconditions or postconditions, define Cell.spec : Contract with that shape, Requires and Ensures, " ++
  "then use abbrev Cell.signature := Cell.spec.signature. Its inputs and results carry proofs, with .val for the underlying value. " ++
  "Define Cell.codecs : IO (Codecs Cell.signature) separately from the types. " ++
  "Use contract and codec refs ⟨digest⟩ wrapping digests returned by Digest.ofBytes in IO. " ++
  "ArgumentCodec.none, one, and pair map ordinary Lean inputs to positional arguments. Use ArgumentCodec.refine to supply input proofs. " ++
  "Use Codecs.ofJson for a constant output type with standard JSON instances. " ++
  "Use Codecs.withArguments for an indexed result or a result decoder that reconstructs a proof. " ++
  "In Cell/Implementation.lean, import Cell.Contract and define Cell.run : Cell.signature.Run. " ++
  "It takes the declared input and returns the declared result in Eff Cell.signature.effects."

end System.Cell.Project
