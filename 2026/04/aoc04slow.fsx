// Advent of Code 2026. Day 04: Perilous Pier.
// dotnet fsi aoc04slow.fsx

open System
open System.IO

let readLines = 
    File.ReadAllLines
    >> Array.filter (fun line -> line <> String.Empty)
    >> Array.toList

let readText = 
    File.ReadAllText >> fun s -> s.Trim()

let matchChunks (chunks : char list list) : bool = 
    let len = chunks |> List.head |> List.length 
    [ 0 .. len - 1 ] 
    |> List.map (fun i -> chunks |> List.map (fun chunk -> if i < List.length chunk then chunk[i] else '?') |> Set.ofList |> Set.remove '?')
    |> List.forall (fun unique -> Set.count unique <= 1)

let findPattern (s : string) = 
    let chars = Seq.toList s
    let rec loop (n : int) =
        if n > s.Length then failwith "?"
        let chunks = chars |> List.chunkBySize n
        if matchChunks chunks then n 
        else loop (n + 1)
    loop 1 

let run fileName = 
    let lines = readLines fileName
    lines |> List.map findPattern |> List.sum |> printfn "%d"
    let text = readText fileName |> fun s -> s.Replace ("\n", "")
    text |> findPattern |> printfn "%d"

run "input.txt"