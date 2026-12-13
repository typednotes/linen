/- The effect rows admitted by the standard standalone Cell worker. -/
import Lean.Data.Json
import Linen.Control.Monad.Effect.FileSystem.CurrentDirectory
import Linen.Control.Monad.Effect.Random

namespace System.Cell.Standalone

open Control.Monad.Effect
open Control.Monad.Effect.FileSystem (CurrentDirectory)

/-- The standalone worker's supported effect rows. -/
inductive Runtime : List (Type → Type) → Type 1 where
  /-- Compute a pure result. -/
  | pure : Runtime []
  /-- Read metadata in the worker's current directory. -/
  | directory : Runtime [CurrentDirectory]
  /-- Draw bounded random indices from system entropy. -/
  | random : Runtime [Random]

/-- The standalone effect selection used by project authors. -/
inductive Effects where
  | pure
  | currentDirectory
  | random
  deriving Lean.FromJson

/-- The exact effect row admitted by the standard worker for this selection. -/
def Effects.row : Effects → List (Type → Type)
  | .pure => []
  | .currentDirectory => [CurrentDirectory]
  | .random => [Random]

/-- Evidence that a signature's effect row has a standalone runtime. -/
class Supported (effects : List (Type → Type)) where
  /-- The runtime that can interpret this row. -/
  runtime : Runtime effects

instance : Supported [] := ⟨.pure⟩
instance : Supported [CurrentDirectory] := ⟨.directory⟩
instance : Supported [Random] := ⟨.random⟩

/-- Evaluate a standalone computation with the runtime for its declared row.
    The directory runtime is rooted at the worker's working directory. -/
def interpret {effects : List (Type → Type)} [supported : Supported effects] {α : Type}
    (computation : Eff effects α) : IO (Except String α) :=
  match supported.runtime with
  | .pure => pure (.ok computation.run)
  | .directory => do
    return .ok (← CurrentDirectory.runAt ⟨"."⟩ computation)
  | .random => do
    return .ok (← computation.handle (m := IO))

end System.Cell.Standalone
