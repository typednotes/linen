/- Bounded random choices backed by the host's system entropy. -/
import Linen.Control.Monad.Effect
import Linen.Control.Monad.Effect.Handler

namespace Control.Monad.Effect

/-- Request one random index in an inclusive, bounded range. -/
inductive Random : Type → Type where
  /-- Draw from the inclusive range identified by its final index. -/
  | drawIndex (last : UInt32) : Random (Fin (last.toNat + 1))

namespace Random

/-- Draw from `0` through `last`, with a proof that the result is in range. -/
def index {effects : List (Type → Type)} [Data.OpenUnion.Member Random effects] (last : UInt32) :
    Eff effects (Fin (last.toNat + 1)) :=
  send (.drawIndex last : Random (Fin (last.toNat + 1)))

/-- Reject the incomplete final bucket rather than biasing a modulo draw. -/
def indexOfWord (last : UInt32) (word : UInt64) : Option (Fin (last.toNat + 1)) :=
  let size := last.toNat + 1
  let limit := UInt64.size / size * size
  if word.toNat < limit then
    some ⟨word.toNat % size, Nat.mod_lt _ (Nat.zero_lt_succ _)⟩
  else none

private def draw (last : UInt32) : IO (Fin (last.toNat + 1)) := do
  repeat
    let bytes ← IO.getRandomBytes 8
    unless bytes.size == 8 do throw (IO.userError "system entropy returned fewer than eight bytes")
    if let some value := indexOfWord last bytes.toUInt64LE! then return value

/-- Read fresh host entropy for each operation. Errors from the entropy source propagate. -/
instance instHandlerIO : Handler Random IO where
  handle
    | .drawIndex last => draw last

end Random
end Control.Monad.Effect
