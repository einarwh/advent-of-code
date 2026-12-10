// Advent of Code 2026. Day 08: Word Pass.
// dotnet fsi aoc08.fsx

open System
open System.IO

type Specification = {
    seed: string 
    start: int 
    length: int 
}

module String =
    let reverse (s : string) = 
        let arr = s.ToCharArray()
        Array.Reverse arr 
        new string(arr)

let parseSpecification (lines : string list) : Specification = 
    let values = lines |> List.map (fun s -> s.Split(": ")[1])
    match values with 
    | [a; b; c] -> 
        { seed = a; start = int b; length = int c }
    | _ -> failwith "?"

let readLines = 
    File.ReadAllLines
    >> Array.filter (fun line -> line <> String.Empty)
    >> Array.toList

let expand (step : int) (str : string) = 
    let segment = str.Substring(step - 1, step) 
    let expanded = str + String.reverse segment
    printfn "STEP %d:" step 
    printfn "%s" str
    printfn "%s" expanded
    expanded

let findPassword (spec : Specification) = 
    let rec loop step str = 
        printfn "LOOP step=%d str=%s" step str
        if String.length str >= spec.start + spec.length then 
            str.Substring(spec.start - 1, spec.length) 
        else 
            str |> expand step |> loop (step + 1)
    loop 1 spec.seed

let run fileName = 
    let lines = readLines fileName
    lines |> printfn "%A"
    let spec = parseSpecification lines 
    printfn "%A" spec
    findPassword spec |> printfn "%A"

// run "sample.txt"
run "input.txt"

