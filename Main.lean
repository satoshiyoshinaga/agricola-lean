import Agricola

open Agricola

private def usageText : String :=
  "Usage: agricola [init [seed] [--draft] | rpc | stdio | --help]\n\n" ++
  "Commands:\n" ++
  "  init [seed]           Output initial 5-player GameState JSON (optionally stage-shuffled by seed)\n" ++
  "  init --draft [seed]   Output initial 5-player GameState JSON with random seating and 7-card draft\n" ++
  "  rpc                   Read one JSON request from stdin and write one JSON response line to stdout\n" ++
  "  stdio                 Long-running JSONL loop: one request per line, flushed response per line\n" ++
  "  --help, -h            Show this help message"

private partial def readAllStdin (stdin : IO.FS.Stream) (acc : String := "") : IO String := do
  let line ← stdin.getLine
  if line == "" then
    return acc
  else
    readAllStdin stdin (acc ++ line)

private partial def stdioLoop (stdin stdout : IO.FS.Stream) : IO Unit := do
  let line ← stdin.getLine
  if line == "" then
    return ()
  else if line.toList.all Char.isWhitespace then
    stdioLoop stdin stdout
  else
    stdout.putStrLn (handleJsonRequest line)
    stdout.flush
    stdioLoop stdin stdout

def main (args : List String) : IO UInt32 := do
  match args with
  | ["--help"] | ["-h"] =>
    IO.println usageText
    return 0
  | ["init"] =>
    IO.println (initResponseJson none)
    return 0
  | ["init", "--draft"] =>
    IO.println (initResponseJson none true true)
    return 0
  | ["init", "--draft", seedStr] | ["init", seedStr, "--draft"] =>
    match seedStr.toNat? with
    | some seed =>
      IO.println (initResponseJson (some seed) true true)
      return 0
    | none =>
      IO.eprintln s!"invalid seed: {seedStr} (expected natural number)"
      return 1
  | ["init", seedStr] =>
    match seedStr.toNat? with
    | some seed =>
      IO.println (initResponseJson (some seed))
      return 0
    | none =>
      IO.eprintln s!"invalid seed: {seedStr} (expected natural number)"
      return 1
  | ["rpc"] =>
    let stdin ← IO.getStdin
    let raw ← readAllStdin stdin
    IO.println (handleJsonRequest raw)
    return 0
  | ["stdio"] =>
    let stdin ← IO.getStdin
    let stdout ← IO.getStdout
    stdioLoop stdin stdout
    return 0
  | _ =>
    IO.eprintln usageText
    return 1
