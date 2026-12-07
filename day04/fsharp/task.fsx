open System.IO
open System.Collections.Generic

let D = false

let calculateBarcodesInstruction (barcodePattern: string) : int =
    let barcodePattern = barcodePattern.TrimEnd '?'
    let normalizedBarcodePattern = barcodePattern.TrimStart '?'
    if normalizedBarcodePattern.Length = 0 then 1
    else
    let charMap = Dictionary<char, List<int>>()
    let positions = new List<int>()
    positions.Add(1)
    charMap.Add(normalizedBarcodePattern[0], positions)
    for i = 1 to normalizedBarcodePattern.Length - 1 do
        let c = normalizedBarcodePattern[i]
        if c <> '?' then
            let present, positions = charMap.TryGetValue(c)
            if present then
                positions.Add(i)
            else
                let positions = new List<int>()
                positions.Add(i)
                charMap.Add(c, positions)

    let rec validateLength currentInstructionsCount (program: string) i =  
        if i > normalizedBarcodePattern.Length - 1 then 
            (program, currentInstructionsCount)
        else
            let programIndex = i % currentInstructionsCount
            let programChar = program[programIndex]
            let c = normalizedBarcodePattern[i]
            if D then printfn "Checking char %c and program char %c at position %d for program %s" c programChar i program
            if programChar = '?' && c <> '?' then
                let newProgram = program.Substring(0, programIndex) + c.ToString() + program.Substring(programIndex + 1)
                if D then printfn "Building new program %s" newProgram
                validateLength currentInstructionsCount newProgram (i + 1)
            else
                if c <> programChar && c <> '?' then
                    ("", 0)
                else
                    validateLength currentInstructionsCount program (i+1)

    let rec findMinimum currentInstructionsCount =
        let program = normalizedBarcodePattern.Substring(0, currentInstructionsCount)
        if D then printfn "Finding minimum for %s" program
        let found, instructions = validateLength currentInstructionsCount program currentInstructionsCount
        if found.Length > 0 then (found, instructions)
        else findMinimum (currentInstructionsCount + 1)

    if charMap.Count = 1 then 1
    else
    let (program, instructions) = findMinimum charMap.Count
    if D then 
        printfn "found program %s" program
    instructions

let assertInstructionsCount (barcode: string) expectedInstructionsCount = 
    let instructionsCount = calculateBarcodesInstruction barcode
    if instructionsCount <> expectedInstructionsCount then
        printfn "[error] The expected instructions count for barcode %s is %d, but %d was calculated" barcode expectedInstructionsCount instructionsCount              

assertInstructionsCount "rgbrgbrgbr" 3
assertInstructionsCount "o??v???y" 5
assertInstructionsCount "??bg?v??" 4
assertInstructionsCount "??b?????" 1
assertInstructionsCount "???" 1
assertInstructionsCount "v??b" 2
assertInstructionsCount "b?b???gb" 5
assertInstructionsCount "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r" 16

let content = File.ReadAllLines("../input.txt")
if D then content |> Array.iter (fun i -> printfn "%d %s" (calculateBarcodesInstruction i) i)
let totalInstructions = content |> Array.map calculateBarcodesInstruction |> Array.sum
printfn "Part 1: %d" totalInstructions
let largeBarcode = System.String.Join("", content)
let largeInstructions = calculateBarcodesInstruction largeBarcode
printfn "Part 2: %d" largeInstructions