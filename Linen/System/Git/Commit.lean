/- Full Git commit identifiers shared by source descriptors and package manifests. -/

namespace System.Git

/-- A full Git commit SHA: 40 (SHA-1) or 64 (SHA-256) lowercase hexadecimal digits. -/
structure CommitSha where
  private mk ::
  /-- The hexadecimal digits. -/
  hex : String
  deriving Repr, DecidableEq, Hashable

/-- Whether `s` is a full lowercase hexadecimal Git commit SHA. -/
def CommitSha.isValid (s : String) : Bool :=
  (s.length == 40 || s.length == 64) && s.all fun c => c.isDigit || ('a' ≤ c && c ≤ 'f')

/-- Parse a full Git commit SHA; this does not check whether the commit exists. -/
def CommitSha.ofString? (s : String) : Option CommitSha :=
  if CommitSha.isValid s then some ⟨s⟩ else none

instance : ToString CommitSha := ⟨CommitSha.hex⟩

/-- The all-zero SHA: well formed, naming no commit. -/
instance : Inhabited CommitSha := ⟨⟨String.ofList (List.replicate 40 '0')⟩⟩

end System.Git
