# TODO

## Portable Lean cells

- [ ] Implement the [release archive design](docs/cell-packages.md#release-archive-design):
  ship intent, a Lean system specification and a Lean executable signature
  with signed artifacts for multiple targets, plus an optional complete Lake
  source tree, in one `.cell`. Preserve support for existing variant archives.
- [ ] Let Lode export Lun's compiler-attested workers with their semantic
  release names. Exercise the generated addition cell through both typed
  transports.
- [ ] Wire Lun's operator-selected precompiled graph endpoint to Linen's
  `ReactivePlan`. Existing compiler-managed Lun graphs retain their own ABI.
  Adapt that compiler ABI to decode dependent results against the actual input.
- [ ] Store and retain named releases, immutable variants, and their
  authoring records in the authorized Typednotes project. Enforce release
  uniqueness when persisting catalog entries and coordinate trust and
  retention with Lun.

The common format and typed worker clients are documented in
[Cell packages](docs/cell-packages.md).
