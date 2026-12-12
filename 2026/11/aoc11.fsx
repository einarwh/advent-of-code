// Advent of Code 2026. Day 11: Sprawling Warehouse.
// dotnet fsi aoc11.fsx

open System
open System.IO
open System.Text.RegularExpressions

type Operation = Add of int64 | Sub of int64

type Conditional = GreaterThan of int64 | LessThan of int64 

type Instruction = 
    { operation : Operation 
      conditional : Conditional option }

type Value = 
    | Number of int64 
    | NegativeInf 
    | PositiveInf 

type Range = 
    { start : Value
      stop : Value }

let addition (n : int64) (acc : int64) : int64 = 
    acc + n 

let add (n : int64) (value : Value) : Value = 
    match value with 
    | Number it -> Number (it + n) 
    | _ -> value

let sub (n : int64) (value : Value) : Value =
    match value with 
    | Number it -> Number (n - it) 
    | _ -> value

let additionRange (n : int64) (range : Range) : Range = 
    match range with 
    | { start = start; stop = stop } -> 
        { start = add n start; stop = add n stop }

let additionRangeList (n : int64) (ranges : Range list) : Range list = 
    ranges |> List.map (additionRange n)

//{ start = 10; stop = 20 } 15 - x => { start = 15 - 20; stop = 15 - 10 } => { start = -5; stop = 5 }
//{ start = 10; stop = 20 } 15 + x => { start = 15 + 20; stop = 15 + 10 } => { start = 35; stop = 25 }

let subtractionRange (n : int64) (range : Range) : Range = 
    match range with 
    | { start = start; stop = stop } -> 
        let start' = sub n start 
        let stop' = sub n stop 
        if start' < stop' then 
            { start = start'; stop = stop' }
        else 
            { start = stop'; stop = start' }

let subtractionRangeList (n : int64) (ranges : Range list) : Range list = 
    ranges |> List.map (subtractionRange n)

let subtraction n acc : int64 = 
    n - acc

let lessThan y acc : bool =
    acc < y

let greaterThan y acc : bool = 
    acc > y 

let withConditional (operation : int64 -> int64) (conditional : int64 -> bool) (acc : int64)  = 
    if conditional acc then 
        operation acc 
    else 
        acc 

let withDebugging (s : string) (operation : int64 -> int64) = 
    fun acc -> 
        let result = operation acc 
        printfn "%s" s
        printfn "acc: %d -> %d" acc result
        printfn ""
        result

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
            condFunction |> withConditional opFunction // |> withDebugging (instructionAsString insn)
        | None -> 
            opFunction // |> withDebugging (instructionAsString insn)

let maybeSplitRange (limit : int64) (range : Range) : Range list = 
    // limit: 200 
    // start: ---, stop: +++ 
    // [---, 200-1]; [200, +++]
    match range with 
    | { start = start; stop = stop } -> 
        match start, stop with 
        | NegativeInf, PositiveInf -> 
            [ { start = NegativeInf; stop = Number (limit - 1L) }
              { start = Number limit; stop = PositiveInf }] 
        | NegativeInf, Number stopNum -> 
            // stopNum vs limit? 
            // EQUAL: LIMIT = START (both 200)
            // [-INF, 200], limit: 200
            // [-INF, 199], [200, 200]

            if limit > stopNum then // what if it's equal? apply!
                [ range ]
            else 
                [ { start = start; stop = Number (limit - 1L) }
                  { start = Number limit; stop = stop }] 
        | Number startNum, PositiveInf -> 
            // startNum vs limit?
            // EQUAL: LIMIT = START (both 200)
            // [200, +INF], limit: 200
            // [???, 199], [200, +INF], DONT SPLIT!
            if limit <= startNum then // what if it's equal? don't apply!
                [ range ]
            else 
                [ { start = start; stop = Number (limit - 1L) }
                  { start = Number limit; stop = stop }] 
        | Number startNum, Number stopNum -> 
            // startNum and stopNum vs limit 
            if startNum < limit && stopNum > limit - 1L then 
                // SPLIT 
                [ { start = start; stop = Number (limit - 1L) }
                  { start = Number limit; stop = stop }] 
            else 
                [ range ] 
        | _ -> [ range ] 
let evaluate (inst : Instruction) (ranges : Range list) : Range list = 
    match inst with 
    | { operation = op; conditional = maybeCond } -> 
        match maybeCond with 
        | Some cond -> 
            // Find ranges that contain the split and split them!
            // Also, all ranges must be handled.
            match cond with 
            | GreaterThan limit ->  
                // What if limit is 400? 
                // All ranges whose start is greater than limit: outside limit, apply the instruction.
                // All ranges whose stop is less than or equal to limit: outside limit, do not apply the instruction. 
                // In between: start <= limit && stop > limit 
                // Create ranges: [start, limit]; [limit+1, stop]
                let ranges' = ranges |> List.collect (maybeSplitRange limit)
                ranges'
            | LessThan limit ->  
                // What if limit is 400? 
                // All ranges whose stop is less than limit: apply the instruction.
                // All ranges whose start is greater than or equal to limit: not apply the instruction. 
                // In between: start < limit && stop >= limit 
                // Create ranges: [start; limit - 1]; [limit, stop]
                ranges
        | None -> 
            match op with 
            | Add n -> ranges |> additionRangeList n
            | Sub n -> ranges |> subtractionRangeList n 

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
    // BOTH 
    printfn "\n======================="
    printfn "BOTH INFINITIES"
    { start = NegativeInf; stop = PositiveInf }
    |> maybeSplitRange 200
    |> printfn "%A"
    // NEGATIVE
    printfn "\n======================="
    printfn "NEGATIVE INFINITY"
    { start = NegativeInf; stop = Number 200 }
    |> maybeSplitRange 100
    |> printfn "%A"
    { start = NegativeInf; stop = Number 199 }
    |> maybeSplitRange 200
    |> printfn "%A"
    { start = NegativeInf; stop = Number 200 }
    |> maybeSplitRange 200
    |> printfn "%A"
    { start = NegativeInf; stop = Number 201 }
    |> maybeSplitRange 200
    |> printfn "%A"
    // POSITIVE 
    printfn "\n======================="
    printfn "POSITIVE INFINITY"
    { start = Number 100; stop = PositiveInf }
    |> maybeSplitRange 200
    |> printfn "%A"
    { start = Number 199; stop = PositiveInf }
    |> maybeSplitRange 200
    |> printfn "%A"
    { start = Number 200; stop = PositiveInf }
    |> maybeSplitRange 200
    |> printfn "%A"
    { start = Number 201; stop = PositiveInf }
    |> maybeSplitRange 200
    |> printfn "%A"
    printfn "\n======================="
    printfn "FINITE START AND STOP"
    { start = Number 100; stop = Number 300 }
    |> maybeSplitRange 200
    |> printfn "%A"
    { start = Number 199; stop = Number 300 }
    |> maybeSplitRange 200
    |> printfn "%A"
    { start = Number 200; stop = Number 300 }
    |> maybeSplitRange 200
    |> printfn "%A"
    { start = Number 201; stop = Number 300 }
    |> maybeSplitRange 200
    |> printfn "%A"
    { start = Number 100; stop = Number 199 }
    |> maybeSplitRange 200
    |> printfn "%A"
    { start = Number 100; stop = Number 200 }
    |> maybeSplitRange 200
    |> printfn "%A"
    { start = Number 100; stop = Number 201 }
    |> maybeSplitRange 200
    |> printfn "%A"

    0

run "input.txt"
