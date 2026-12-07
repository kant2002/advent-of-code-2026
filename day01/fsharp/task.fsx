open System.IO
open System.Collections.Generic

let content = File.ReadAllLines("../input.txt") |> Seq.map int
let stats =
    content 
    |> Seq.fold (fun (d: Dictionary<int, int>) (n: int) -> 
        if d.ContainsKey n then 
            d[n] <- d[n] + 1
        else
            d[n] <- 1
        d) (Dictionary())
let sortedDescending = stats |> Seq.sortByDescending (fun i -> i.Value) |> Seq.take 3
let multiplyTopThree = sortedDescending |> Seq.fold (fun r i -> r * i.Key) 1
printfn "Part 1  %d" multiplyTopThree
let sortedAscending = stats |> Seq.sortBy (fun i -> i.Value) |> Seq.take 3
let multiplyLeastThree = sortedAscending |> Seq.fold (fun r i -> r * i.Key) 1
printfn "Part 2 %d" multiplyLeastThree