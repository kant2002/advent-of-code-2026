open System.IO
open System.Collections.Generic

let content = File.ReadAllLines("../../input.txt") |> Seq.map int
let stats =
    content 
    |> Seq.fold (fun (d: Dictionary<int, int>) (n: int) -> 
        if d.ContainsKey n then 
            d[n] <- d[n] + 1
        else
            d[n] <- 1
        d) (Dictionary())
let sorted = stats |> Seq.sortByDescending (fun i -> i.Value) |> Seq.take 3
//sorted |> Seq.toList |> printfn "%A"
let multiply = sorted |> Seq.fold (fun r i -> r * i.Key) 1
printfn "Top three %d" multiply