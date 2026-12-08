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

let findEdges (map : Map<int, Set<int>>) = 
    map 
    |> Seq.toList 
    |> List.map (fun kvp -> kvp.Key, kvp.Value)
    |> List.filter (fun (_, conns) -> Set.count conns < 4) 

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
        let edges' = Set.remove light edges 
        let border' = light :: border
        let lookup' = lookup |> Map.remove light 
        let dx', dy' = 
            if Set.contains light corners then -dy, dx 
            else dx, dy
        let connections = Map.find light lookup |> Set.toList 
        let candidates = connections |> List.filter (fun c -> Set.contains c edges)
        match candidates with 
        | [] -> List.rev border'
        | _ -> 
            let chosen = candidates |> List.head 
            let pos = x + dx', y + dy'
            loop chosen pos (dx', dy') edges' corners lookup' border'
    let corners = findCorners lookup |> List.map fst 
    let light = corners |> List.head
    let edges = findEdges lookup |> List.map fst |> Set.ofList
    loop light (0, 0) (0, -1) edges (corners |> Set.ofList) lookup []

let findCircles lookup =
    let rec loop seen outer circles inner = 
        match outer with 
        | [] -> 
            let distinct = inner |> List.rev |> List.distinct
            let circles' = distinct :: circles 
            if List.length distinct = 1 then circles' |> List.rev 
            else loop seen distinct circles' []
        | it :: outer' ->
            let seen' = Set.add it seen 
            let excluded = Set.union seen (outer |> Set.ofList)
            let connections = Map.find it lookup
            let candidates = Set.difference connections excluded |> Set.toList
            match candidates with 
            | [] -> loop seen' outer' circles inner 
            | [x] -> loop seen' outer' circles (x :: inner)
            | _ -> failwith "?" 
    let border = findBorder lookup 
    loop Set.empty border [border] []

let createGrid circles = 
    let rec loop (x0, y0) (x, y) (dx, dy) (dim : int) currentCircle remainingCircles (grid : Map<int*int, int>) = 
        match currentCircle with 
        | it :: rest -> 
            let grid' = Map.add (x, y) it grid 
            if dim = 0 then grid' 
            else 
                let dx', dy' = 
                    if (x - x0 + y - y0) % dim = 0 then -dy, dx 
                    else dx, dy
                let x', y' = x + dx', y + dy'
                loop (x0, y0) (x', y') (dx', dy') dim rest remainingCircles grid' 
        | _ -> 
            start (x + 1, y + 1) remainingCircles grid 
    and start (x, y) circles grid = 
        match circles with
        | [] -> grid 
        | circle :: rest -> 
            let dim = List.length circle / 4
            loop (x, y) (x, y) (0, -1) dim circle rest grid 
    start (0, 0) circles Map.empty

let findLight light grid = 
    Map.findKey (fun _ v -> v = light) grid 

let rotate (grid : Map<int*int, int>) =
    let max = grid.Keys |> Seq.max |> fst
    let center = max / 2
    grid 
    |> Map.toList 
    |> List.map (fun ((x, y), v) -> (y, 2 * center - x), v)
    |> Map.ofList

let shift (dx, dy) (grid : Map<int*int, int>) = 
    grid 
    |> Map.toList 
    |> List.map (fun ((x, y), v) -> (x + dx, y + dy), v) 
    |> Map.ofList 

let mirror (grid : Map<int*int, int>) = 
    grid |> Map.toList |> List.map (fun ((x, y), v) -> (y, x), v) |> Map.ofList 

let alignPos1 (x1, y1) grid = 
    let _x1, _y1 = findLight 1 grid 
    let dx, dy = x1 - _x1, y1 - _y1 
    shift (dx, dy) grid 

let isAligned pos1 pos2 pos3 grid = 
    findLight 1 grid = pos1 && findLight 2 grid = pos2 && findLight 3 grid = pos3 

let solve grid = 
    let rec tryRotation i (g : Map<int*int,int>) = 
        if i < 4 then 
            let aligned1 = alignPos1 (47, 30) g 
            if isAligned (47, 30) (29, 59) (56, 35) aligned1 then
                aligned1 |> findLight 2026 |> Some
            else 
                tryRotation (i + 1) (rotate g)
        else 
            None
    grid |> tryRotation 0 
    |> Option.orElse (grid |> mirror |> tryRotation 0)

let run fileName = 
    let lines = readLines fileName
    let parsed = lines |> List.map parseLine
    let lookup = toMap parsed
    // idjit map |> printfn "%A"
    let circles = findCircles lookup
    circles |> List.rev |> List.head |> List.head |> printfn "%d"
    let grid = createGrid circles
    solve grid |> Option.get |> printfn "%A"

run "input.txt"
