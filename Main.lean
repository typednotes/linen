import Linen.Data.Json
import Linen.System.Console.Ansi

import Linen.System.Cell.Cli

open System.Console.Ansi

/-- Linen's command line entry point, including its precompiled cell tools. -/
def main (args : List String) : IO UInt32 := do
  match args with
  | "cell" :: rest => System.Cell.Cli.main rest
  | ["--help"] | ["-h"] => IO.println "Usage: linen cell --help"; return 0
  | [] => IO.println (setFg .red ++ s!"Hello, {Data.Json.Value.null.isNull}!"); return 0
  | _ => IO.eprintln "Usage: linen cell --help"; return 2
