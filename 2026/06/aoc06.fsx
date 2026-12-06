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
    // connections |> List.map (fun c -> light, c)

let readLines = 
    File.ReadAllLines
    >> Array.filter (fun line -> line <> String.Empty)
    >> Array.toList

let add (source : int) (targets : Set<int>) (map : Map<int, Set<int>>) : Map<int, Set<int>> =
    let update maybe = 
        match maybe with 
        | Some existing -> Some <| Set.union existing targets 
        | None -> Some targets 
    Map.change source update map

let toMap connList : Map<int, Set<int>> = 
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

let findCorners (map : Map<int, Set<int>>) : (int * Set<int>) list = 
    map 
    |> Seq.toList 
    |> List.map (fun kvp -> kvp.Key, kvp.Value)
    |> List.filter (fun (_, conns) -> Set.count conns = 2) 

let solve map = 
    let dim = Map.count map |> double |> sqrt |> int 
    let distanceToMiddle = dim - 1
    let rec loop (i : int) (seen : Set<int>) (currList : int list) : Set<int> = 
        if i = distanceToMiddle then 
            currList |> Set.ofList 
        else 
            let candidates = 
                currList 
                |> List.map (fun c -> Map.find c map) 
                |> Set.unionMany 
            let unseen = Set.difference candidates seen 
            let seen' = Set.union seen unseen
            let nextList = unseen |> Set.toList 
            match nextList with 
            | [] -> failwith "?"
            | _ -> 
                loop (i + 1) seen' nextList 
    let corners = findCorners map 
    let sets = corners |> List.map (fun (light, _) -> loop 0 Set.empty [ light ])
    let result = Set.intersectMany sets |> Set.toList |> List.head 
    printfn "%A" result
    result 

let run fileName = 
    let lines = readLines fileName
    let parsed = lines |> List.map parseLine
    let map = toMap parsed
    solve map |> printfn "%A"

run "input.txt"
