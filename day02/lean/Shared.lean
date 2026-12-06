import Std.Data.HashMap

def fieldPattern := s!"roygbv"

def travelDistance (field: String) (program: String): Nat := Id.run do
  let mut startPosition := field.pos! (String.Pos.Raw.mk 1)
  for i in [0:program.length] do
    let c := program.get! (String.Pos.Raw.mk i)
    let pos := (field.sliceFrom startPosition).find? c
    startPosition := pos.getD startPosition
  field.pos program[startPosition]?
  0
