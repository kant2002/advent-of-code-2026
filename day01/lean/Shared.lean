import Std.Data.HashMap

def parseNumbers (input : String) : Except String (List Nat) :=
  (input.splitOn "\n").filterMap (fun line =>
    let trimmed := line.trimAscii.toString
    if trimmed.isEmpty then none else some trimmed
  ) |>.mapM fun line =>
    match line.toNat? with
    | some number => .ok number
    | none => .error s!"Invalid natural number: {line}"

def topThree (numbers : List Nat) : Option (Nat × Nat × Nat) :=
  --let frequencies := numbers.eraseDups.map fun number => (number, numbers.count number)
  let frequencies := numbers.foldl
    (fun (acc: Std.HashMap Nat Nat) (number: Nat) =>
      let numberCount: Nat := Option.getD acc[number]? 0 + 1
      let updatedAcc: Std.HashMap Nat Nat := acc.insert number (numberCount)
      updatedAcc
    ) (Std.HashMap.emptyWithCapacity numbers.length)
  let sorted := frequencies.iter.toList.mergeSort fun a b =>
    a.2 > b.2 || (a.2 == b.2 && a.1 ≤ b.1)
  match sorted with
  | (a, _) :: (b, _) :: (c, _) :: _ => some (a, b, c)
  | _ => none

def leastThree (numbers : List Nat) : Option (Nat × Nat × Nat) :=
  --let frequencies := numbers.eraseDups.map fun number => (number, numbers.count number)
  let frequencies := numbers.foldl
    (fun (acc: Std.HashMap Nat Nat) (number: Nat) =>
      let numberCount: Nat := Option.getD acc[number]? 0 + 1
      let updatedAcc: Std.HashMap Nat Nat := acc.insert number (numberCount)
      updatedAcc
    ) (Std.HashMap.emptyWithCapacity numbers.length)
  let sorted := frequencies.iter.toList.mergeSort fun a b =>
    a.2 < b.2 || (a.2 == b.2 && a.1 ≤ b.1)
  match sorted with
  | (a, _) :: (b, _) :: (c, _) :: _ => some (a, b, c)
  | _ => none
