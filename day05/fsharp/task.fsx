open System.IO
open System.Collections.Generic

let D = false

let rec replaceNumbers (divisor:int) value i1 i2 =
    let p1 = value % divisor
    let p1 = if p1 = i1 then i2 else p1
    let p2 = value / divisor
    if p2 = 0 then p1
    else replaceNumbers divisor p2 i1 i2 * divisor + p1

let rec toOct value =
    if value = 0 then 0 
    else
    let p1 = value / 8 
    let p2 = value % 8
    (toOct p1) * 10 + p2

let capValue oldNum num =
    if num > 9999 then oldNum else num 

let applyInstruction value (instruction:string) = 
    let newValue = 
        match instruction.Trim('[', ']') with 
        | "oct" -> toOct value
        | "bksp" -> value / 10
        | instruction -> 
            if instruction[0] = '*' then
                let mulVal = int (instruction.Substring(1))
                value * mulVal
            elif instruction[0] = '/' then
                let divVal = int (instruction.Substring(1))
                value / divVal
            else
                let parts = instruction.Split("->", 2)
                match parts with
                | [| numStr |] -> value * 10 + int numStr
                | [| str1 ; str2 |] -> replaceNumbers 10 value (int str1) (int str2)
                | _ -> failwithf "not implemented (%s)" instruction
    capValue value newValue

let assertInstruction initialValue (instruction: string) expectedValue = 
    let value = applyInstruction initialValue instruction
    if value <> expectedValue then
        printfn "[error] The expected value after apply instructio %s to %d is %d, but %d was calculated" instruction initialValue expectedValue value              

let rec sumAllInstruction (initialValue: int) (instructions: string array) depth = 
    if depth = 0 then initialValue
    else
    let newInitialValue = initialValue + (instructions |> Array.map (applyInstruction initialValue) |> Array.sum)
    sumAllInstruction newInitialValue instructions (depth - 1)

let rec helper (instructions: string seq) (finalSet: HashSet<int>) (set: HashSet<int>) depth =
    if depth = 0 || set.Count = 0 then finalSet
    else 
        let newSet = HashSet<int>()
        Seq.allPairs instructions set |> Seq.toArray |> Seq.iter (fun (ins, value) -> newSet.Add(applyInstruction value ins) |> ignore)
        if D then printfn "Depth == %d" depth
        if D then set |> Seq.iter (printfn "%d")
        if D then printfn "Depth %d new %d" depth newSet.Count
        newSet.ExceptWith(finalSet)
        finalSet.UnionWith(newSet)
        helper instructions finalSet newSet (depth - 1)
        
let findAllDistinctValues (instructions: string seq) depth =
    let result = HashSet<int>()
    result.Add(0) |> ignore
    helper instructions result result depth

assertInstruction 0 "[3]" 3
assertInstruction 3 "[3]" 33
assertInstruction 0 "[*11]" 0
assertInstruction 123 "[*11]" 1353
assertInstruction 118 "[/7]" 16
assertInstruction 16 "[/7]" 2
assertInstruction 101 "[1->8]" 808
assertInstruction 0 "[0->8]" 8
assertInstruction 123 "[oct]" 173
assertInstruction 173 "[oct]" 255
assertInstruction 26 "[bksp]" 2
assertInstruction 2 "[bksp]" 0
assertInstruction 4096 "[*2]" 8192
assertInstruction 8192 "[*2]" 8192

let content = File.ReadAllText("../input.txt")
let instructions = content.Split(' ')

let distinctNumbers = findAllDistinctValues instructions 3
if D then printfn "%A" instructions
if D then distinctNumbers |> Seq.sort |> Seq.iter (printfn "%d")
let sum = distinctNumbers |> Seq.sum
printfn "Part 1: %d" sum
let allDistinctNumbers = findAllDistinctValues instructions 10000
let allSum = allDistinctNumbers |> Seq.sum
printfn "Part 2: %d" allSum
