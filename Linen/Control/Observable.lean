/- Finite cold observables with explicit, caller-scheduled delays. -/
import Lean.Data.Json
import Linen.Control.Monad.Effect

namespace Control

/-- One instruction in a finite observable. -/
inductive Observable.Event (α : Type) where
  | emit (value : α)
  | wait (milliseconds : Nat)
  deriving BEq, DecidableEq, Lean.ToJson, Lean.FromJson

/-- A finite cold observable. Its instructions emit values or wait for a
    relative number of milliseconds. Constructing one performs no effects. -/
structure Observable (α : Type) where
  /-- Source-ordered emissions and waits. -/
  instructions : List (Observable.Event α)
  deriving Lean.ToJson, Lean.FromJson

namespace Observable

/-- The value of a port in the current scheduler turn. A quiet port does
    not carry its previous value. -/
structure Occurrence (α : Type) where
  value : Option α

/-- Emit each value immediately, in list order. -/
def ofList (values : List α) : Observable α := ⟨values.map Event.emit⟩

/-- Delay an observable, including its completion if it emits no values. -/
def delay (milliseconds : Nat) (source : Observable α) : Observable α :=
  ⟨.wait milliseconds :: source.instructions⟩

/-- Subscribe to the second observable after the first one completes. -/
def append (first second : Observable α) : Observable α :=
  ⟨first.instructions ++ second.instructions⟩

/-- Concatenate one inner observable per emission, including its waits.
    Empty observables emit nothing; equal values are separate occurrences. -/
def flatMap (source : Observable α) (next : α → Observable β) : Observable β :=
  ⟨source.instructions.flatMap fun
    | .emit value => (next value).instructions
    | .wait milliseconds => [.wait milliseconds]⟩

instance : Monad Observable where
  pure value := ofList [value]
  bind := flatMap

instance : LawfulMonad Observable := by
  refine LawfulMonad.mk' _ ?_ ?_ ?_
  · rintro α ⟨events⟩
    change flatMap ⟨events⟩ (fun value => ofList [value]) = ⟨events⟩
    induction events with
    | nil => rfl
    | cons event rest ih =>
      have same := congrArg Observable.instructions ih
      simp [flatMap, ofList] at same
      cases event <;> simp [flatMap, ofList, same]
  · intro α β value next
    change flatMap (ofList [value]) next = next value
    cases h : next value
    simp [flatMap, ofList, h]
  · rintro α β γ ⟨events⟩ next after
    change flatMap (flatMap ⟨events⟩ next) after =
      flatMap ⟨events⟩ (fun value => flatMap (next value) after)
    induction events with
    | nil => rfl
    | cons event rest ih =>
      have same := congrArg Observable.instructions ih
      simp [flatMap] at same
      cases event <;> simp [flatMap, same]

/-- Collect until the next positive wait or completion. The suffix following
    a wait is data that can be persisted and resumed without replay. -/
private def collect (now : Nat) (values : List α) :
    List (Event α) → List α × Observable α × Option Nat
  | [] => (values.reverse, ⟨[]⟩, none)
  | .emit value :: rest => collect now (value :: values) rest
  | .wait 0 :: rest => collect now values rest
  | .wait (milliseconds + 1) :: rest => (values.reverse, ⟨rest⟩, some (now + milliseconds + 1))

/-- Lower an effectful observable to a caller-scheduled producer. Effects that
    construct the stream run only on subscription, never on resumed steps. -/
def step (start : Monad.Effect.Eff effects (Observable α)) (now : Nat)
    (state : Option (Observable α)) :
    Monad.Effect.Eff effects (List α × Observable α × Option Nat) := do
  let source ← match state with
    | none => start
    | some source => pure source
  return collect now [] source.instructions

/-- Run a finite observable in virtual time without sleeping. Relative waits
    advance the supplied clock; values retain their order even at equal times. -/
def timeline (source : Observable α) (start : Nat := 0) : List (Nat × α) := Id.run do
  let mut now := start
  let mut values := []
  for event in source.instructions do
    match event with
    | .emit value => values := (now, value) :: values
    | .wait milliseconds => now := now + milliseconds
  return values.reverse

/-- A periodic cold source with a caller-owned clock. First schedule without
    emitting, then emit the sample at the elapsed tick index (starting at 1).
    Late calls skip missed ticks and retain the original phase. -/
def periodic (milliseconds : Nat) (sample : Nat → α) (now : Nat) (state : Option Nat) :
    Monad.Effect.Eff [] (List α × Nat × Option Nat) :=
  let origin := state.getD now
  let period := max 1 milliseconds
  let tick := (now - origin) / period
  let next := max (now + 1) (origin + (tick + 1) * period)
  pure (if state.isSome then [sample tick] else [], origin, some next)

end Observable
end Control
