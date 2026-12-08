// Advent of Code 2026. Day 06: Obscured Airfield.
// dotnet fsi aoc06.fsx

open System
open System.IO

module Grid =
    let width grid =
        Array2D.length2 grid
    let height grid =
        Array2D.length1 grid
    let get (grid : int option[,]) (x, y) =
        Array2D.get grid y x
    let set (grid : int option[,]) (x, y) (value : int) = 
        Array2D.set grid y x (Some value)
    let tryGet (grid : int option[,]) (x, y) =
        if x < 0 || x >= width grid || y < 0 || y >= height grid then
            None
        else
            Some (get grid (x, y))
    let getPositions (grid : int option[,]) =
        let w = width grid
        let h = height grid
        [for x in [0..w-1] do for y in [0..h-1] -> (x, y)]
    let fromNestedList (lst : int option list list) =
        let width = lst |> List.head |> List.length
        let height = lst |> List.length
        Array2D.init height width (fun y x -> lst |> List.item y |> List.item x)
    let init height width = 
        Array2D .init height width (fun _ _ -> None)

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

let findEdges (map : Map<int, Set<int>>) = 
    map 
    |> Seq.toList 
    |> List.map (fun kvp -> kvp.Key, kvp.Value)
    |> List.filter (fun (_, conns) -> Set.count conns < 4) 

let checkFilter grid (light, conns) = 
    printfn "LIGHT %A HAS CONNS %A" light conns
    let filtered = Set.filter (fun c -> not <| Map.containsKey c grid) conns
    printfn "FILTERED: %A HAS CONNS %A" light filtered
    Set.count filtered < 4

let findNextEdges (grid : Map<int, int*int>) (map : Map<int, Set<int>>) = 
    printfn "FIND NEXT EDGES???"
    grid.Keys |> Seq.iter (fun k -> printfn "G %d: %A" k (Map.find k grid))

    map 
    |> Seq.toList 
    |> List.map (fun kvp -> kvp.Key, kvp.Value)
    |> List.filter (fun (light, conns) -> checkFilter grid (light, conns)) 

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

let findBorder (lookup : Map<int, Set<int>>) = 
    let rec loop light (x, y) (dx, dy) (edges : Set<int>) (corners : Set<int>) (lookup : Map<int, Set<int>>) (border : int list) = 
        // printfn "\n##################################"
        // printfn "loop ID=%A POS=%A" light (x, y)
        let edges' = Set.remove light edges 
        let border' = light :: border
        let lookup' = lookup |> Map.remove light 
        let dx', dy' = 
            if Set.contains light corners then 
                // printfn "CORNER! ROTATE"
                -dy, dx 
            else 
                // printfn "Plain edge, continuing..."
                dx, dy
        let connections = Map.find light lookup |> Set.toList 
        // printfn "connected to %d: %A" light connections
        let candidates = 
            connections |> List.filter (fun c -> Set.contains c edges)
        // printfn "candidates %A" candidates
        // printfn "number of candidates? %d" (List.length candidates)
        match candidates with 
        | [] -> List.rev border'
        | _ -> 
            // if List.length candidates > 1 then 
            //     printfn "MORE THAN 1 CANDIDATE, MUST CHOOSE ONE AT RANDOM"
            let chosen = candidates |> List.head 
            // printfn "CHOSEN %A" chosen
            let pos = x + dx', y + dy'
            loop chosen pos (dx', dy') edges' corners lookup' border'

    let corners = findCorners lookup |> List.map fst 
    let light = corners |> List.head
    let edges = findEdges lookup |> List.map fst |> Set.ofList
    printfn "%A" edges
    loop light (0, 0) (0, -1) edges (corners |> Set.ofList) lookup []

// let findCircles border (lookup : Map<int, Set<int>>) = 
//     let rec loop seen circles circle = 

let rec findCircles outer lookup =
    let rec loop seen outer circles inner = 
        // printfn "findCircles-loop inner=%A" inner
        match outer with 
        | [] -> 
            // printfn "OUTER IS EMPTY"
            let distinct = inner |> List.rev |> List.distinct
            let circles' = distinct :: circles 
            if List.length distinct = 1 then circles' |> List.rev 
            else 
                loop seen distinct circles' []
        | it :: outer' ->
            let seen' = Set.add it seen 
            let excluded = Set.union seen (outer |> Set.ofList)
            let connections = Map.find it lookup
            let candidates = Set.difference connections excluded |> Set.toList
            match candidates with 
            | [] -> loop seen' outer' circles inner 
            | [x] -> 
                // printfn "x=%A" x
                loop seen' outer' circles (x :: inner)
            | _ -> failwith "?" 
    loop Set.empty outer [outer] []

let run fileName = 
    let lines = readLines fileName
    let parsed = lines |> List.map parseLine
    let map = toMap parsed
    idjit map |> printfn "%A"
    let border = findBorder map 
    let circles = findCircles border map
    match circles |> List.rev with 
    | [middle] :: t -> printfn "%A" middle
    | _ -> failwith "?"

    // printfn "%A" circles
    0

run "input.txt"
// run "input.txt"
