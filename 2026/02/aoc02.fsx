// Advent of Code 2026. Day 02: Fulminating Farmland.
// dotnet fsi aoc02.fsx

open System
open System.IO

let rec cycle letters = 
    seq { 
        yield! letters
        yield! cycle letters 
    }

let waypoints = cycle ['r'; 'o'; 'y'; 'g'; 'b'; 'v']

let travel program = 
    let rec loop (d : int) (wp : char seq) (p : char list) = 
        let current = Seq.head wp 
        let wp' = Seq.tail wp
        match p with 
        | [] -> d 
        | h :: t -> 
            if current = h then
                loop (d + 1) wp' t 
            else 
                loop (d + 1) wp' p
    loop 0 (Seq.tail waypoints) program

let run fileName = 
    let program = File.ReadAllText(fileName).Trim()
    program |> Seq.toList |> travel |> printfn "%d"
 
run "sample.txt"
run "sample2.txt"
run "sample3.txt"
run "sample4.txt"
run "input.txt"
