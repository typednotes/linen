# Git identifiers

- **S1. Commit IDs.** `CommitSha` accepts exactly 40 or 64 lowercase
  hexadecimal digits, preserves their text, and does not resolve refs or
  check whether the commit exists.
- **S2. Remote coordinates.** `Remote` validates Git branch names and parses
  HTTPS repository URLs (including GitHub and GitLab) and explicitly enabled
  local file URLs. Parsing makes no network requests.
