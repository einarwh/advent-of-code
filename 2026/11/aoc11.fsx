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
    | Infinity 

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
        match start, stop with 
        | Infinity, Infinity -> range 
        | Infinity, Number it -> { start = Number (n - it); stop = Infinity }
        | Number it, Infinity -> { start = Infinity; stop = Number (n - it) }
        | Number a, Number b -> 
            let a' = n - a 
            let b' = n - b 
            if a' < b' then 
                { start = Number a'; stop = Number b' }
            else 
                { start = Number b'; stop = Number a' }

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

let opToStr (op : Operation) : string = 
    match op with 
    | Add n -> sprintf "acc + %d" n
    | Sub n -> sprintf "%d - n" n 

let condToStr (cond : Conditional) : string = 
    match cond with 
    | GreaterThan n -> sprintf "if acc > %d" n
    | LessThan n -> sprintf "if acc < %d" n 

let instToStr (inst : Instruction) : string = 
    match inst with 
    | { operation = op; conditional = maybe } -> 
        match maybe with 
        | Some cond -> 
            opToStr op + " " + condToStr cond 
        | None -> 
            opToStr op 

let rangeToStr (r : Range) = sprintf "[%A,%A]" r.start r.stop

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
        | Infinity, Infinity -> 
            [ { start = Infinity; stop = Number (limit - 1L) }
              { start = Number limit; stop = Infinity }] 
        | Infinity, Number stopNum -> 
            // stopNum vs limit? 
            // EQUAL: LIMIT = START (both 200)
            // [-INF, 200], limit: 200
            // [-INF, 199], [200, 200]

            if limit > stopNum then // what if it's equal? apply!
                [ range ]
            else 
                [ { start = start; stop = Number (limit - 1L) }
                  { start = Number limit; stop = stop }] 
        | Number startNum, Infinity -> 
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

let debugMaybeSplitRange ch (limit : int64) (range : Range) : Range list = 
    let result = maybeSplitRange limit range 
    if List.length result > 1 then 
        let s1 = rangeToStr range  
        let s2 = rangeToStr result[0] 
        let s3 = rangeToStr result[1]
        printfn "Range %s split on %s %d into %s and %s" s1 ch limit s2 s3
    result

let isLessThan limit number = 
    match number with 
    | Infinity -> true 
    | Number n -> n < limit 

let isGreaterThan limit number = 
    match number with 
    | Infinity -> true 
    | Number n -> n > limit 

let evaluate (inst : Instruction) (ranges : Range list) : Range list = 
    printfn "\n>===================="
    printfn "evaluate: %s (%d ranges)" (instToStr inst) (List.length ranges)
    ranges |> List.iter (fun r -> printfn "%s" (rangeToStr r))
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
                let ranges' = ranges |> List.collect (debugMaybeSplitRange ">=" (1L + limit))
                let toApply, ignored = List.partition (fun r -> isGreaterThan limit r.start) ranges'
                let applied = 
                    match op with 
                    | Add n -> toApply |> additionRangeList n 
                    | Sub n -> toApply |> subtractionRangeList n 
                let result = applied @ ignored
                printfn "AFTER CONDITIONAL OP"
                result |> List.iter (fun r -> printfn "%s " (rangeToStr r))
                result
            | LessThan limit ->  
                // What if limit is 400? 
                // All ranges whose stop is less than limit: apply the instruction.
                // All ranges whose start is greater than or equal to limit: not apply the instruction. 
                // In between: start < limit && stop >= limit 
                // Create ranges: [start; limit - 1]; [limit, stop]
                printfn "ranges: %d" (List.length ranges)
                let ranges' = ranges |> List.collect (debugMaybeSplitRange "<" limit)
                printfn "ranges': %d" (List.length ranges')
                let toApply, ignored = List.partition (fun r -> isLessThan limit r.stop) ranges'
                let applied = 
                    match op with 
                    | Add n -> toApply |> additionRangeList n 
                    | Sub n -> toApply |> subtractionRangeList n 
                let result = applied @ ignored
                printfn "result': %d" (List.length result)
                printfn "AFTER CONDITIONAL OP"
                result |> List.iter (fun r -> printfn "%s " (rangeToStr r))
                result
        | None -> 
            match op with 
            | Add n -> 
                let ranges' = ranges |> additionRangeList n
                printfn "AFTER ADDITION"
                ranges' |> List.iter (fun r -> printfn "%s " (rangeToStr r))
                ranges' 
            | Sub n -> 
                let ranges' = ranges |> subtractionRangeList n 
                printfn "AFTER SUBTRACTION"
                ranges' |> List.iter (fun r -> printfn "%s " (rangeToStr r))
                ranges'

let evaluateAll instructions = 
    let rec loop instructions ranges = 
        printfn "\nevaluation loop"
        match instructions with 
        | [] -> ranges 
        | inst :: rest -> 
            printfn "selected: %s" (instToStr inst)
            ranges |> evaluate inst |> loop rest 
    let infinity = { start = Infinity; stop = Infinity }
    loop instructions [ infinity ]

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
    // // BOTH 
    // printfn "\n======================="
    // printfn "BOTH INFINITIES"
    // { start = Infinity; stop = Infinity }
    // |> maybeSplitRange 200
    // |> printfn "%A"
    // // NEGATIVE
    // printfn "\n======================="
    // printfn "NEGATIVE INFINITY"
    // { start = Infinity; stop = Number 200 }
    // |> maybeSplitRange 100
    // |> printfn "%A"
    // { start = Infinity; stop = Number 199 }
    // |> maybeSplitRange 200
    // |> printfn "%A"
    // { start = Infinity; stop = Number 200 }
    // |> maybeSplitRange 200
    // |> printfn "%A"
    // { start = Infinity; stop = Number 201 }
    // |> maybeSplitRange 200
    // |> printfn "%A"
    // // POSITIVE 
    // printfn "\n======================="
    // printfn "POSITIVE INFINITY"
    // { start = Number 100; stop = Infinity }
    // |> maybeSplitRange 200
    // |> printfn "%A"
    // { start = Number 199; stop = Infinity }
    // |> maybeSplitRange 200
    // |> printfn "%A"
    // { start = Number 200; stop = Infinity }
    // |> maybeSplitRange 200
    // |> printfn "%A"
    // { start = Number 201; stop = Infinity }
    // |> maybeSplitRange 200
    // |> printfn "%A"
    // printfn "\n======================="
    // printfn "FINITE START AND STOP"
    // { start = Number 100; stop = Number 300 }
    // |> maybeSplitRange 200
    // |> printfn "%A"
    // { start = Number 199; stop = Number 300 }
    // |> maybeSplitRange 200
    // |> printfn "%A"
    // { start = Number 200; stop = Number 300 }
    // |> maybeSplitRange 200
    // |> printfn "%A"
    // { start = Number 201; stop = Number 300 }
    // |> maybeSplitRange 200
    // |> printfn "%A"
    // { start = Number 100; stop = Number 199 }
    // |> maybeSplitRange 200
    // |> printfn "%A"
    // { start = Number 100; stop = Number 200 }
    // |> maybeSplitRange 200
    // |> printfn "%A"
    // { start = Number 100; stop = Number 201 }
    // |> maybeSplitRange 200
    // |> printfn "%A"
    // printfn "============X===X=X==X=X==X=="
    // let inst = { operation = Add 48; conditional = Some <| LessThan 460 }
    // let infinity = { start = Infinity; stop = Infinity }
    // let ranges = evaluate inst [ infinity ]
    // printfn "%A" ranges
    // printfn "???????????????????"
    instList |> evaluateAll |> printfn "%A"

    0

// acc = acc + 48 if acc < 460
run "sample.txt"

// let r = {start = Infinity; stop = Number 459L} 
// printfn "%A" (rangeToStr r)
// r |> subtractionRange 1538 |> rangeToStr |> printfn "%A"

// let r2 = {start = Number 460; stop = Infinity} 
// printfn "%A" (rangeToStr r2)
// r2 |> subtractionRange 1538 |> rangeToStr |> printfn "%A"