// Advent of Code 2026. Day 06: Obscured Airfield.
// dotnet fsi aoc06.fsx

open System
open System.IO

module String = 
    let split (splitter : string) (s : string) = 
        s.Split splitter

let parseLine s =
    let parts = String.split "-" s |> Array.toList 
    let light = int parts[0]
    let connections = parts[1] |> String.split "," |> Array.toList |> List.map int 
    light, connections
    // connections |> List.map (fun c -> light, c)

let readLines = 
    File.ReadAllLines
    >> Array.filter (fun line -> line <> String.Empty)
    >> Array.toList

let addToMap (light : int) (cs : Set<int>) (map : Map<int, Set<int>>) =
    let map' = 
        match Map.tryFind light map with 
        | Some values -> 
            let combined = values |> List.append cs |> List.distinct
            Map.add light combined map 
        | None -> 
            Map.add light cs map 
    cs |> 


let toMap connList : Map<int, int list> = 
    let rec loop connList map = 
        match connList with 
        | [] -> map 
        | (light, cs) :: t -> 
            let map' = addToMap (light, cs) map 
            loop t map'
    loop connList Map.empty 
            
let run fileName = 
    let lines = readLines fileName
    // lines |> printfn "%A"
    let parsed = lines |> List.map parseLine
    parsed |> printfn "%A"

run "sample.txt"
