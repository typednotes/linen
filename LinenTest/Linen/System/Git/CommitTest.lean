import Linen.System.Git.Commit

open System.Git (CommitSha)

-- A pinned Git source can use the full SHA-1 or SHA-256 object ID, but not a ref.
#guard (CommitSha.ofString? "0123456789abcdef0123456789abcdef01234567").map toString ==
  some "0123456789abcdef0123456789abcdef01234567"
#guard CommitSha.isValid (String.ofList (List.replicate 64 'a'))
#guard (CommitSha.ofString? "main").isNone
