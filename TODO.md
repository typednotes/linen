# TODO

## Portable Lean cells

- [ ] Evaluate packaging multiple artifacts for the same target by ABI version,
  including native libraries built for different Lean compiler revisions.
  If needed, make the signed manifest map each target and ABI version to its
  artifact, and test that loading and linking require an exact compatible ABI.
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
