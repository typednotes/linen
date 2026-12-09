import Linen.Control.Observable

open Control

private def expand (n : Nat) : Observable Nat :=
  Observable.append (pure n) (Observable.delay 2 (pure (n + 10)))

-- S1: bind concatenates inner streams, with duplicate emissions and waits.
#guard ((Observable.ofList [1, 1, 2] >>= expand).instructions) ==
  [.emit 1, .wait 2, .emit 11, .emit 1, .wait 2, .emit 11, .emit 2, .wait 2, .emit 12]

-- S2: resumption consumes the saved suffix instead of reconstructing the stream.
private def first := (Observable.step (pure (expand 1) : Monad.Effect.Eff [] _) 100 none).run
#guard first.1 == [1] && first.2.2 == some 102
private def second :=
  (Observable.step (pure (expand 42) : Monad.Effect.Eff [] _) 102 (some first.2.1)).run
#guard second.1 == [11] && second.2.2.isNone

-- S3: virtual time and a stable periodic phase, even after a late wake-up.
#guard (expand 2).timeline 100 == [(100, 2), (102, 12)]
private def late := (Observable.periodic 1000 id 2110 (some 1000)).run
#guard late.1 == [1] && late.2.2 == some 3000
