import Linen.System.Cell.Archive

open System.Cell.Archive (Member)

-- S16: A single archive layout assigns predictable names to the manifest and targets.
#guard Member.manifest.name == "manifest.toml"
#guard (Member.worker 0).name == "workers/0"
#guard (Member.worker 1).name == "workers/1"
#guard Member.source.name == "source.bundle"
