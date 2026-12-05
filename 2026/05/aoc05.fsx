// Advent of Code 2026. Day 05: Rhythmic Factory.
// dotnet fsi aoc05.fsx

open System
open System.Text.RegularExpressions
open System.IO

let append (n : int) (value : int) : int = 
    value * 10 + n 

let multiply (n : int) (value : int) : int = 
    value * n 

let divide (n : int) (value : int) : int = 
    value / n 

let replace (original : int) (replacement : int) (value : int) : int = 
    let str = string value 
    let rep = str.Replace(string original, string replacement) 
    int rep 

let oct (value : int) : int = 
    let s = Convert.ToString(value, 8)
    int <| s

let bksp (value : int) : int = 
    value / 10

let safe (button : int -> int) (value : int) : int =
    let v = button value 
    if v > 9999 then value else v

let readText = 
    File.ReadAllText >> fun s -> s.Trim()

let solve (unlimited : bool) (maxButtonPresses : int) (buttons : (int -> int) list) = 
    let rec loop (buttonPresses : int) (valueSet : Set<int>) = 
        if unlimited || buttonPresses < maxButtonPresses then
            let values = valueSet |> Set.toList 
            let values' = values |> List.collect (fun v -> buttons |> List.map (fun b -> b v))
            let valueSet' = values' |> Set.ofList 
            if Set.count valueSet' > Set.count valueSet then 
                loop (buttonPresses + 1) valueSet'
            else 
                valueSet'
        else 
            valueSet
    let set = Set.empty |> Set.add 0
    let res = loop 0 set 
    res |> Set.toList |> List.sum

let tryParseAppend s = 
    let m = Regex.Match(s, @"^\[(\d+)\]$")
    if m.Success then
        let value = int m.Groups.[1].Value
        Some <| append value 
    else
        None

let tryParseMultiply s = 
    let m = Regex.Match(s, @"^\[\*(\d+)\]$")
    if m.Success then
        let value = int m.Groups.[1].Value
        Some <| multiply value 
    else
        None

let tryParseDivide s = 
    let m = Regex.Match(s, @"^\[/(\d+)\]$")
    if m.Success then
        let value = int m.Groups.[1].Value
        Some <| divide value 
    else
        None

let tryParseReplace s = 
    let m = Regex.Match(s, @"^\[(\d+)->(\d+)\]$")
    if m.Success then
        let value1 = int m.Groups.[1].Value
        let value2 = int m.Groups.[2].Value
        Some <| replace value1 value2  
    else
        None

let tryParseOct s = 
    if s = "[oct]" then Some oct else None 

let tryParseBksp s = 
    if s = "[bksp]" then Some bksp else None 

let parseButton (s : string) : int -> int = 
    tryParseAppend s
    |> Option.orElse (tryParseMultiply s)
    |> Option.orElse (tryParseDivide s)
    |> Option.orElse (tryParseReplace s)
    |> Option.orElse (tryParseOct s)
    |> Option.orElse (tryParseBksp s)
    |> Option.defaultValue id 

let run fileName = 
    let text = readText fileName
    let buttons = text.Split " " |> Array.toList |> List.map parseButton
    let limitedButtons = buttons |> List.map (fun b -> safe b)
    solve false 3 limitedButtons |> printfn "%d"
    solve true 3 limitedButtons |> printfn "%d"
    0

run "input.txt"
