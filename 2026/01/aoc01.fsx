// Advent of Code 2026. Day 01: Dusty Shed.
// dotnet fsi aoc01.fsx

open System
open System.IO

let readLines = 
    File.ReadAllLines
    >> Array.filter (fun line -> line <> String.Empty)
    >> Array.toList

let solve sorter ids = 
    let sorted = 
        ids |> List.countBy id
            |> sorter snd  
            |> List.take 3 
            |> List.map fst 
    match sorted with 
    | [a;b;c] -> a * b * c
    | _ -> failwith "?"

let run fileName = 
    let ids = readLines fileName |> List.map int 
    ids |> solve List.sortByDescending |> printfn "%d"
    ids |> solve List.sortBy |> printfn "%d"

run "input.txt"
