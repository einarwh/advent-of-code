// Advent of Code 2026. Day 02: Fulminating Farmland.
// dotnet fsi aoc02.fsx

open System.IO

let distance position instruction = 
    match position, instruction with 
    | 'r', 'r' -> 6 
    | 'r', 'o' -> 1
    | 'r', 'y' -> 2 
    | 'r', 'g' -> 3 
    | 'r', 'b' -> 4 
    | 'r', 'v' -> 5 

    | 'o', 'r' -> 5 
    | 'o', 'o' -> 6
    | 'o', 'y' -> 1 
    | 'o', 'g' -> 2 
    | 'o', 'b' -> 3 
    | 'o', 'v' -> 4 
    
    | 'y', 'r' -> 4 
    | 'y', 'o' -> 5
    | 'y', 'y' -> 6 
    | 'y', 'g' -> 1 
    | 'y', 'b' -> 2 
    | 'y', 'v' -> 3 

    | 'g', 'r' -> 3 
    | 'g', 'o' -> 4
    | 'g', 'y' -> 5 
    | 'g', 'g' -> 6 
    | 'g', 'b' -> 1 
    | 'g', 'v' -> 2 

    | 'b', 'r' -> 2 
    | 'b', 'o' -> 3
    | 'b', 'y' -> 4 
    | 'b', 'g' -> 5 
    | 'b', 'b' -> 6 
    | 'b', 'v' -> 1 

    | 'v', 'r' -> 1 
    | 'v', 'o' -> 2
    | 'v', 'y' -> 3 
    | 'v', 'g' -> 4 
    | 'v', 'b' -> 5 
    | 'v', 'v' -> 6 

    | _ -> failwith "?"

let next instruction = 
    match instruction with 
    | 'r' -> 'v'
    | 'o' -> 'r'
    | 'y' -> 'o'
    | 'g' -> 'y'
    | 'b' -> 'g'
    | 'v' -> 'b'
    | _ -> failwith "?"

let rearrange (program : char list) = 
    let rec loop (acc : char list) (current : char) (lookup : Map<char, int>) = 
        if Map.isEmpty lookup then 
            acc 
        else 
            match Map.tryFind current lookup with 
            | Some count -> 
                let acc' = acc @ List.replicate count current 
                let lookup' = Map.remove current lookup
                loop acc' (next current) lookup'
            | None -> 
                loop acc (next current) lookup
    let counted = program |> List.countBy id 
    let lookup = counted |> Map.ofList 
    loop [] 'r' lookup

let travel program = 
    let rec loop (total : int) (current : char) (p : char list) = 
        match p with 
        | [] -> total
        | h :: t -> 
            let d = distance current h 
            loop (total + d) h t 
    loop 0 'r' program

let run fileName = 
    let program = File.ReadAllText(fileName).Trim() |> Seq.toList 
    program |> travel |> printfn "%d"
    program |> rearrange |> travel |> printfn "%d"

run "input.txt"
