/- Proof-carrying refinements of existing effect interfaces. -/
import Linen.Control.Monad.Effect

namespace Control.Monad.Effect

/-- Admit only requests that satisfy an additional application policy. The
    unrestricted base effect is absent from the refined computation's row. -/
inductive Restricted {base : Type → Type} (permits : (α : Type) → base α → Bool) : Type → Type where
  /-- Perform a base request with evidence of the additional permission. -/
  | request {α : Type} (operation : base α) (allowed : permits α operation = true) : Restricted permits α

/-- Submit a policy-approved request, with `decide` for static arguments. -/
def Restricted.send {base : Type → Type} {permits : (α : Type) → base α → Bool}
    {effects : List (Type → Type)} {α : Type} [Data.OpenUnion.Member (Restricted permits) effects]
    (operation : base α) (allowed : permits α operation = true := by decide) : Eff effects α :=
  Control.Monad.Effect.send (Restricted.request (permits := permits) operation allowed)

/-- Let a trusted interpreter reuse the base effect's handler after every
    request has been checked at the refined boundary. -/
def Restricted.expand {base : Type → Type} {permits : (α : Type) → base α → Bool} {α : Type} :
    Eff [Restricted permits] α → Eff [base] α :=
  reinterpret fun | .request operation _ => Control.Monad.Effect.send operation

end Control.Monad.Effect
