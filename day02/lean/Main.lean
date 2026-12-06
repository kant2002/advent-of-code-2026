import Shared

#guard travelDistance fieldPattern "obbvb" == 16

def part1 : IO Unit := do
  let input ← IO.FS.readFile "../test.txt"
  IO.println input


def main : IO Unit := do
  part1
  -- part2
