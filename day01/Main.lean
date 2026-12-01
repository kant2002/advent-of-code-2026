import Day01

def main : IO Unit := do
  let input ← IO.FS.readFile "input.txt"
  let numbers ← match parseNumbers input with
    | .ok numbers => pure numbers
    | .error message => throw (IO.userError message)
  match topThree numbers with
  | some (a, b, c) => IO.println (a * b * c)
  | none => throw (IO.userError "Input must contain at least three distinct natural numbers")
