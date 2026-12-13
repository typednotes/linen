# Observables and scheduled sources

- **S1. Composition.** `Control.Observable B` describes an ordered finite stream
  of `B` occurrences and relative waits. `pure` emits once. `flatMap` subscribes
  to one inner stream per emission and concatenates them in order, preserving
  waits and duplicate values. `ofList []` emits nothing.
- **S2. Execution.** `step` runs the constructing `Eff` only on subscription.
  It emits up to the next positive wait (or completion), returning a
  serializable suffix and an absolute wake-up time. The caller supplies time
  and persists that suffix. No worker sleeps, subscribes in the background,
  or replays effects to reconstruct a suffix.
- **S3. Clocks.** `timeline` runs finite observables in virtual time and retains
  every occurrence, even at equal timestamps. `periodic` supplies a resumable
  source with an absolute deadline and stable phase. A late call emits the
  current tick only and skips missed ticks. `Occurrence A` represents a fresh
  value or a quiet port in one scheduler turn.
- **S4. Indefinite subscriptions.** `Step B S` describes one turn of a
  scheduled source: ordered emissions, state, and a required wake-up time.
  `Cursor.start` and `Cursor.resume state` are distinct even when the state
  serializes as null. `periodicTurn` starts without emitting, preserves the
  original phase, emits at most one tick per due call, skips missed ticks,
  and does not emit on an early poll. `Step.mapM` can sample those emissions
  with effects while preserving the continuation and deadline.
