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
    let connections = parts[1] |> String.split "," |> Array.toList |> List.map int |> Set.ofList
    light, connections

let readLines = 
    File.ReadAllLines
    >> Array.filter (fun line -> line <> String.Empty)
    >> Array.toList

let add source targets map =
    let update maybe = 
        match maybe with 
        | Some existing -> Some <| Set.union existing targets 
        | None -> Some targets 
    Map.change source update map

let toMap connList = 
    let rec loop connList map = 
        match connList with 
        | [] -> map 
        | (light, cs) :: t -> 
            let lightSet = Set.empty |> Set.add light 
            let map' = 
                cs 
                |> Set.toList 
                |> List.fold (fun m c -> add c lightSet m) (add light cs map)
            loop t map'
    loop connList Map.empty 

let findCorners (map : Map<int, Set<int>>) = 
    map 
    |> Seq.toList 
    |> List.map (fun kvp -> kvp.Key, kvp.Value)
    |> List.filter (fun (_, conns) -> Set.count conns = 2) 

let idjit map = 
    let walk (seen, current) = 
        let candidates = 
            current
            |> Set.toList  
            |> List.map (fun c -> Map.find c map) 
            |> Set.unionMany 
        let unseen = Set.difference candidates seen 
        Set.union seen unseen, unseen 
    let rec loop walks = 
        let intersection = walks |> List.map snd |> Set.intersectMany
        if Set.isEmpty intersection then 
            walks |> List.map walk |> loop
        else 
            intersection |> Set.toList |> List.head 
    findCorners map 
    |> List.map (fun (light, _) -> Set.empty, Set.add light Set.empty)
    |> loop

let run fileName = 
    let lines = readLines fileName
    let parsed = lines |> List.map parseLine
    let map = toMap parsed
    idjit map |> printfn "%A"

run "sample.txt"
run "input.txt"
