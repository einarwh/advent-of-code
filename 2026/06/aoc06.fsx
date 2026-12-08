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
    // printfn "%A" edges
    loop light (0, 0) (0, -1) edges (corners |> Set.ofList) lookup []

let rec findCircles outer lookup =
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
    loop Set.empty outer [outer] []

let createGrid circles = 
    let rec loop (x0, y0) (x, y) (dx, dy) (dim : int) currentCircle remainingCircles (grid : Map<int*int, int>) = 
        if x < 0 then failwith "????"
        if y < 0 then failwith "????"
        // printfn "LOOP: %A - dim %d" (x, y) dim
        match currentCircle with 
        | it :: rest -> 
            let grid' = Map.add (x, y) it grid 
            if dim = 0 then grid' 
            else 
                let dx', dy' = 
                    if (x - x0 + y - y0) % dim = 0 then 
                        // printfn "CORNER? %A" (x, y)
                        -dy, dx 
                    else dx, dy
                let x', y' = x + dx', y + dy'
                // printfn "NEXT POS: %A" (x', y')
                loop (x0, y0) (x', y') (dx', dy') dim rest remainingCircles grid' 
        | _ -> 
            start (x + 1, y + 1) remainingCircles grid 
    and start (x, y) circles grid = 
        // printfn "START: (%A) %A circles" (x, y) (List.length circles)
        match circles with
        | [] -> grid 
        | circle :: rest -> 
            let dim = List.length circle / 4
            loop (x, y) (x, y) (0, -1) dim circle rest grid 
    start (0, 0) circles Map.empty

let findLight light grid = 
    Map.findKey (fun _ v -> v = light) grid 

let printLights grid = 
    printfn "............"
    printfn "PRINT LIGHTS"
    grid |> findLight 1 |> printfn "%A"
    grid |> findLight 2 |> printfn "%A"
    grid |> findLight 3 |> printfn "%A"
    printfn "............"

let rotate (grid : Map<int*int, int>) =
    let xMax, _ = grid.Keys |> Seq.max
    let center = xMax / 2
    grid 
    |> Map.toList 
    |> List.map (fun ((x, y), v) -> (y, 2 * center - x), v)
    |> Map.ofList

let move (dx, dy) (x, y) = 
    let x', y' = x + dx, y + dy
    // printfn "MOVE %A -> %A" (x, y) (x', y')
    x', y'

let shift (dx, dy) (grid : Map<int*int, int>) = 
    grid |> Map.toList |> List.map (fun (pos, v) -> move (dx, dy) pos, v) |> Map.ofList 

let tryAlign (x1, y1) (x2, y2) (x3, y3) grid = 
    printfn "TARGET ID 1 %A" (x1, y1)
    printfn "TARGET ID 2 %A" (x2, y2)
    printfn "TARGET ID 3 %A" (x3, y3)

    let (_x1, _y1) = findLight 1 grid 
    printfn "ORIGINAL POS FOR ID 1 %A" (_x1, _y1)
    let dx, dy = x1 - _x1, y1 - _y1 
    printfn "SHIFT BY %A" (dx, dy)
    let grid' = shift (dx, dy) grid 
    printLights grid'
    // printfn "%A" (dx, dy)
    0

let alignPos1 (x1, y1) grid = 
    let _x1, _y1 = findLight 1 grid 
    let dx, dy = x1 - _x1, y1 - _y1 
    shift (dx, dy) grid 

let printGrid grid = 
    let points = 
        [ 0 .. 4 ]
        |> List.collect (fun y -> [ 0 .. 4 ] |> List.map (fun x -> (x, y)))
    points |> List.iter (fun pos -> printfn "%A: %d" pos (Map.find pos grid) )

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
    tryRotation 0 grid 

let run fileName = 
    let lines = readLines fileName
    let parsed = lines |> List.map parseLine
    let map = toMap parsed
    idjit map |> printfn "%A"
    let border = findBorder map 
    let circles = findCircles border map
    circles |> List.rev |> List.head |> List.head |> printfn "%d"
    let grid = createGrid circles
    solve grid |> printfn "%A"
    0

run "input.txt"
// run "input.txt"
