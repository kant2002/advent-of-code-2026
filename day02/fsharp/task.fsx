open System.IO
open System.Collections.Generic
open System.Diagnostics

let defaultField = "roygbv"

let calculateDistance (field: string) (program: string) = 
    let mutable startPos = 0
    let mutable searchPos = 1
    let mutable distance = 0
    for programCode in program do
        let nextPos = field.IndexOf(programCode, searchPos)
        let nextPos = if nextPos = -1 then field.Length + field.IndexOf(programCode) else nextPos
        let distanceTravelled = if nextPos = startPos then field.Length else nextPos - startPos
        distance <- distance + distanceTravelled
        startPos <- (nextPos + field.Length) % field.Length
        //printfn "Char: %c. Next pos: %d, distance %d" programCode nextPos distanceTravelled
        searchPos <- startPos
    distance

let rearrange  (field: string) (program: string) = 
    let mutable result = ""
    for i = field.Length downto 1 do
        let fieldCode = field[(i + field.Length) % field.Length]
        let size = program |> Seq.filter (fun c -> c = fieldCode) |> Seq.length
        result <- result + String.init size (fun x -> fieldCode.ToString())
    result
         

let assertDistance program expectedDistance = 
    let distance = calculateDistance defaultField program
    if distance <> expectedDistance then
        printfn "[error] The expected distance for program %s is %d, but %d was calculated" program expectedDistance distance 

assertDistance "obbvb" 16
assertDistance "roygbv" 11
assertDistance "vbgyor" 30
assertDistance "vvvvvv" 35

let assertRearrange program expectedProgram = 
    let rearrangedProgram = rearrange defaultField program
    if rearrangedProgram <> expectedProgram then
        printfn "[error] The expected rearranged program for %s is %s, but %s was calculated" program expectedProgram rearrangedProgram 

assertRearrange "rybryb" "rrbbyy"
assertRearrange "vrvbvg" "rvvvbg"

assertDistance (rearrange defaultField "rybryb") 32
assertDistance (rearrange defaultField "vrvbvg") 33
assertDistance (rearrange defaultField "groovyyoyo") 55
assertDistance (rearrange defaultField "roygbvroygbvroygbv") 103

let content = File.ReadAllLines("../input.txt")
for line in content do
    let distance = calculateDistance defaultField line
    printfn "Part 1: %d" distance
    let maxDistance = calculateDistance defaultField (rearrange defaultField line)
    printfn "Part 2: %d" maxDistance