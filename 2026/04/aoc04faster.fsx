// Advent of Code 2026. Day 04: Perilous Pier.
// dotnet fsi aoc04.fsx

open System
open System.IO

let readLines = 
    File.ReadAllLines
    >> Array.filter (fun line -> line <> String.Empty)
    >> Array.toList

let readText = 
    File.ReadAllText >> fun s -> s.Trim()

let tryMerge (pattern : string) (s : string) : string option = 
    let rec loop acc pairs = 
        match pairs with 
        | [] -> new String (acc |> List.rev |> List.toArray) |> Some 
        | (a, b) :: rest -> 
            if a = b then loop (a :: acc) rest 
            else 
                if a = '?' then loop (b :: acc) rest 
                else if b = '?' then loop (a :: acc) rest 
                else None
    let pairs = [ 0 .. pattern.Length - 1 ] |> List.map (fun i -> pattern[i], if i < s.Length then s[i] else '?')
    loop [] pairs

let tryMatch (n : int) (full : string) = 
    let initial = full.Substring (0, n)
    let rest = full.Substring n
    let rec loop (pattern : string) (s : string) = 
        match tryMerge pattern s with 
        | Some p -> 
            if s.Length <= pattern.Length then 
                true 
            else 
                loop p (s.Substring pattern.Length)
        | None -> 
            false 
    loop initial rest 

let findPattern (s : string) = 
    let rec loop (n : int) =
        if n > s.Length then failwith "?"
        if tryMatch n s then n 
        else loop (n + 1)
    loop 1 

let run fileName = 
    let lines = readLines fileName
    lines |> List.map findPattern |> List.sum |> printfn "%d"
    let text = readText fileName |> fun s -> s.Replace ("\n", "")
    text |> findPattern |> printfn "%d"

run "input.txt"