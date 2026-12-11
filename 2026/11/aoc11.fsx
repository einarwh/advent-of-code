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

let addition (n : Value) (acc : Value) : Value = 
    acc + n 

let subtraction n acc : Value = 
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

let withDebugging (s : string) (operation : Value -> Value) = 
    fun acc -> 
        let result = operation acc 
        printfn "%s" s
        printfn "acc: %d -> %d" acc result
        printfn ""
        result

let parseLine0 (s : string) : Value -> Value =
    let pattern = "^acc\s=\s(-?\d+|acc)\s(-|\+)\s(acc|-?\d+)(\sif\sacc\s(>|<)\s(-?\d+))?"
    let m = Regex.Match (s, pattern)
    if m.Success then
        let read (ix : int) = m.Groups.[ix].Value
        let instruction = 
            match read 2 with 
            | "+" -> addition (int64 <| read 3) 
            | "-" -> subtraction (int64 <| read 1)
            | unexpected -> failwith <| sprintf "%s?" unexpected
        match read 5 with 
        | ">" -> greaterThan (int64 <| read 6) |> withConditional instruction |> withDebugging s
        | "<" -> lessThan (int64 <| read 6) |> withConditional instruction |> withDebugging s 
        | _ -> instruction |> withDebugging s
    else 
        failwith "no match?"

let parseLine (s : string) : Value -> Value =
    let pattern = "^acc\s=\s(-?\d+|acc)\s(-|\+)\s(acc|-?\d+)(\sif\sacc\s(>|<)\s(-?\d+))?"
    let m = Regex.Match (s, pattern)
    if m.Success then
        let read (ix : int) = m.Groups.[ix].Value
        let instruction = 
            match read 2 with 
            | "+" -> addition (int64 <| read 3) 
            | "-" -> subtraction (int64 <| read 1)
            | unexpected -> failwith <| sprintf "%s?" unexpected
        match read 5 with 
        | ">" -> greaterThan (int64 <| read 6) |> withConditional instruction |> withDebugging s
        | "<" -> lessThan (int64 <| read 6) |> withConditional instruction |> withDebugging s 
        | _ -> instruction |> withDebugging s
    else 
        failwith "no match?"


let compose = List.reduce (>>)

let readLines = 
    File.ReadAllLines
    >> Array.filter (fun line -> line <> String.Empty)
    >> Array.toList

let run fileName = 
    let lines = readLines fileName
    // lines |> printfn "%A"
    let composite = lines |> List.map parseLine |> compose
    composite 2026L |> printfn "%d"
    0

run "input.txt"
