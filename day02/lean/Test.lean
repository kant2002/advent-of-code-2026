import Shared

#guard match parseNumbers "12\n 3\r\n\n0\n" with
  | .ok numbers => numbers == [12, 3, 0]
  | .error _ => false
#guard match parseNumbers "1\n-2\n" with
  | .error message => message == "Invalid natural number: -2"
  | .ok _ => false
#guard topThree [4, 2, 4, 3, 2, 1, 3, 4] == some (4, 2, 3)
#guard topThree [9, 3, 7, 1] == some (1, 3, 7)
#guard topThree [1, 1, 2] == none
