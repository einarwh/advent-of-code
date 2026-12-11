// Advent of Code 2026. Day 11: Sprawling Warehouse.
// dotnet fsi aoc11.fsx

open System
open System.IO
open System.Text.RegularExpressions

type Value = int64

type Operation = Add of int64 | Sub of int64

type Conditional = GreaterThan of int64 | LessThan of int64 

type Instruction = 
    { operation : Operation 
      conditional : Conditional option }

type Range = 
    { start : int64
      stop : int64 }

let addition (n : Value) (acc : Value) : Value = 
    acc + n 

let additionRange (n : int64) (range : Range) : Range = 
    match range with 
    | { start = start; stop = stop } -> { start = start + n; stop = stop + n }

let additionRangeList (n : int64) (ranges : Range list) : Range list = 
    ranges |> List.map (additionRange n)

//{ start = 10; stop = 20 } 15 - x => { start = 15 - 20; stop = 15 - 10 } => { start = -5; stop = 5 }
//{ start = 10; stop = 20 } 15 + x => { start = 15 + 20; stop = 15 + 10 } => { start = 35; stop = 25 }

let subtractionRange (n : int64) (range : Range) : Range = 
    match range with 
    | { start = start; stop = stop } -> 
        let start' = n - start 
        let stop' = n - stop 
        if start' < stop' then 
            { start = start'; stop = stop' }
        else 
            { start = stop'; stop = start' }


let subtraction n acc : Value = 
    n - acc

let additionInReverse (n : Value) (acc : Value) : Value = 
    acc - n 

let subtractionInReverse n acc : Value = 
    // printfn "subtraction in reverse: n=%d - input=%d => output=%d" n (n - acc) acc 
    n - acc

let lessThan y acc : bool =
    acc < y

let greaterThan y acc : bool = 
    acc > y 

let withConditional (operation : Value -> Value) (conditional : Value -> bool) (acc : Value)  = 
    if conditional acc then 
        operation acc 
    else 
        acc 

let withConditionalInReverse (operationInReverse : Value -> Value) (conditional : Value -> bool) (acc : Value) : Value list  = 
    let reversed = acc |> operationInReverse
    // printfn "REVERSED %A <- %A" reversed acc 
    let candidates = [ reversed; acc ]
    // printfn "CANDIDATES %A" candidates
    let possible = 
        [ if conditional reversed then Some reversed else None
          if not <| conditional acc then Some acc else None ]
        |> List.choose id 
    possible 

let withDebugging (s : string) (operation : Value -> Value) = 
    fun acc -> 
        let result = operation acc 
        // printfn "%s" s
        // printfn "acc: %d -> %d" acc result
        // printfn ""
        result

let withDebuggingInReverse (s : string) (operation : Value -> Value list) = 
    fun acc -> 
        let inputs = operation acc 
        // printfn "%s" s
        // printfn "acc: %A -> %d" inputs acc
        // printfn ""
        inputs

let parseLine (s : string) : Instruction =
    let pattern = "^acc\s=\s(-?\d+|acc)\s(-|\+)\s(acc|-?\d+)(\sif\sacc\s(>|<)\s(-?\d+))?"
    let m = Regex.Match (s, pattern)
    if m.Success then
        let read (ix : int) = m.Groups.[ix].Value
        let op = 
            match read 2 with 
            | "+" -> Add (int64 <| read 3) 
            | "-" -> Sub (int64 <| read 1)
            | unexpected -> failwith <| sprintf "%s?" unexpected
        let maybeCond = 
            match read 5 with 
            | ">" -> Some <| GreaterThan (int64 <| read 6)
            | "<" -> Some <| LessThan (int64 <| read 6) 
            | _ -> None
        { operation = op; conditional = maybeCond }
    else 
        failwith "no match?"

let operationAsString op = 
    match op with 
    | Add n -> sprintf "acc = acc + %d" n 
    | Sub n -> sprintf "acc = %d - acc" n 

let conditionalAsString cond = 
    match cond with 
    | GreaterThan n -> sprintf "if acc > %d" n 
    | LessThan n -> sprintf "if acc < %d" n 

let instructionAsString insn = 
    match insn with 
    | { operation = op; conditional = maybeCond } -> 
        match maybeCond with 
        | Some cond -> 
            operationAsString op + " " + conditionalAsString cond 
        | None -> 
            operationAsString op 

let toFunction insn =
    match insn with 
    | { operation = op; conditional = maybeCond } -> 
        let opFunction = 
            match op with 
            | Add n -> addition n 
            | Sub n -> subtraction n 
        match maybeCond with 
        | Some cond -> 
            let condFunction = 
                match cond with 
                | GreaterThan n -> greaterThan n 
                | LessThan n -> lessThan n 
            condFunction |> withConditional opFunction |> withDebugging (instructionAsString insn)
        | None -> 
            opFunction |> withDebugging (instructionAsString insn)

let inReverse (insn : Instruction) = 
    match insn with 
    | { operation = op; conditional = maybeCond } -> 
        let opFunction = 
            match op with 
            | Add n -> additionInReverse n 
            | Sub n -> subtractionInReverse n 
        match maybeCond with 
        | Some cond -> 
            let condFunction = 
                match cond with 
                | GreaterThan n -> greaterThan n 
                | LessThan n -> lessThan n 
            condFunction |> withConditionalInReverse opFunction |> withDebuggingInReverse (instructionAsString insn)
        | None -> 
            (fun acc -> [ opFunction acc ]) |> withDebuggingInReverse (instructionAsString insn)

let readLines = 
    File.ReadAllLines
    >> Array.filter (fun line -> line <> String.Empty)
    >> Array.toList

let run fileName = 
    let lines = readLines fileName
    // lines |> printfn "%A"
    let instList = lines |> List.map parseLine
    let composite = instList |> List.map toFunction |> List.reduce (>>)
    composite 2026 |> printfn "%d"
    
    0

run "input.txt"
