open System.IO
open System.Collections.Generic
open System.Diagnostics

let calculateSquareCount (field: string array) = 
    //printfn "%d %d" field.Length field[0].Length
    let getSquare x y =
        // if y >= field.Length then
        //     printfn "Invalid Y value. (%d, %d). Size %d" x y size
        // if x >= field[y].Length then
        //     printfn "Invalid X value. (%d, %d). Size %d" x y size
        field[y][x]
    let isSquare x y offset size =
        if y >= field.Length then
            printfn "Invalid Y value. (%d, %d). Off./Size (%d, %d)" x y offset size
        if x >= field[y].Length then
            printfn "Invalid X value. (%d, %d). Off./Size (%d, %d)" x y offset size
        if y + size >= field.Length then
            printfn "Invalid Y value. (%d, %d). Off./Size (%d, %d)" x y offset size
        if x + offset >= field[y].Length then
            printfn "Invalid X value. (%d, %d). Off./Size (%d, %d)" x y offset size
        getSquare (x + offset) y = '#' 
            && getSquare x (y + size - offset) = '#'
            && getSquare (x + size) (y + offset) = '#'
            && getSquare (x + size - offset) (y + size) = '#'
    let mutable count = 0
    let mutable countRotated = 0
    for i = 0 to field.Length - 2 do
        for j = 0 to field.Length - 2 do
            for size = 1 to field.Length - 1 - (max i j) do
                if isSquare i j 0 size then
                    count <- count + 1
                for offset = 0 to size - 1 do 
                    if isSquare i j offset size then
                        countRotated <- countRotated + 1
    (count, countRotated)                

let assertSquareCount (field: string) expectedSquare = 
    let (squares, _) = calculateSquareCount (field.Split([|'\r';'\n'|], System.StringSplitOptions.RemoveEmptyEntries ||| System.StringSplitOptions.TrimEntries))
    if squares <> expectedSquare then
        printfn "[error] The expected square count for field %s is %d, but %d was calculated" field expectedSquare squares              
    
let assertRotatedSquareCount (field: string) expectedSquare = 
    let (_, squares) = calculateSquareCount (field.Split([|'\r';'\n'|], System.StringSplitOptions.RemoveEmptyEntries ||| System.StringSplitOptions.TrimEntries))
    if squares <> expectedSquare then
        printfn "[error] The expected rotated square count for field %s is %d, but %d was calculated" field expectedSquare squares 

assertSquareCount 
    """
    #...#
    .....
    .....
    .....
    #...#
    """ 1

assertSquareCount 
    """
    .#..#
    .....
    .....
    .#..#
    .....
    """ 1
    
assertSquareCount 
    """
    .....
    .....
    .##..
    .##..
    .....
    """ 1
    
assertSquareCount 
    """
    #.###
    .##.#
    ##.##
    .#.#.
    .##.#
    """ 1
    
assertSquareCount 
    """
    #..#
    .##.
    .##.
    #..#
    """ 2
    
assertSquareCount 
    """
    #...#
    .....
    ..#.#
    .....
    #.#.#
    """ 2
    
assertSquareCount 
    """
    #...#..
    .......
    ..#...#
    .......
    #...#..
    .......
    ..#...#
    """ 2
    
assertSquareCount 
    """
    .##..
    .##.#
    .....
    #.##.
    ..##.
    """ 2
    
assertSquareCount 
    """
    #.#.#
    .....
    #.#.#
    .....
    #.#.#
    """ 5
    
assertSquareCount 
    """
    #####
    #####
    #####
    #####
    #####
    """ 30
    
assertRotatedSquareCount 
    """
    #...#
    .....
    .....
    .....
    #...#
    """ 1
    
assertRotatedSquareCount 
    """
    .#...
    ....#
    .....
    #....
    ...#.
    """ 1
    
assertRotatedSquareCount 
    """
    ..#..
    .....
    #...#
    .....
    ..#..
    """ 1
    
assertRotatedSquareCount 
    """
    ....#..
    .......
    #......
    .......
    ......#
    .......
    ..#....
    """ 1
    
assertRotatedSquareCount 
    """
    #..#..#
    .......
    .......
    #..#..#
    .......
    .......
    #..#..#
    """ 6
    
assertRotatedSquareCount 
    """
    ..#....
    ....#..
    .#....#
    ...#...
    #....#.
    ..#....
    ....#..
    """ 6
    
assertRotatedSquareCount 
    """
    #.###
    .##.#
    ##.##
    .#.#.
    .##.#
    """ 5
    
assertRotatedSquareCount 
    """
    #######
    #######
    #######
    #######
    #######
    #######
    #######
    """ 196
    
let content = File.ReadAllLines("../input.txt")
let (squares, rotatedSquares) = calculateSquareCount content
printfn "Part 1: %d" squares
printfn "Part 2: %d" rotatedSquares
