// Advent of Code 2026. Day 05: Rhythmic Factory.
// dotnet fsi aoc05.fsx

open System
open System.Text.RegularExpressions
open System.IO

module Group = 
    let get (ix : int) (g : GroupCollection) = 
        int <| g.[ix].Value

let append n value = 
    value * 10 + n 

let multiply n value = 
    value * n 

let divide n value = 
    value / n 

let replace original replacement value = 
    let s = string value 
    int <| s.Replace(string original, string replacement) 

let oct (value : int) = 
    let s = Convert.ToString(value, 8)
    int <| s

let bksp value = 
    value / 10

let limit button value =
    let v = button value 
    if v > 9999 then value else v

let solve limitReached buttons = 
    let rec loop buttonPresses values gained = 
        if limitReached buttonPresses then 
            values 
        else 
            let nextValues = 
                gained 
                |> Set.toArray 
                |> Array.collect (fun v -> buttons |> Array.map (fun b -> b v))
                |> Set.ofArray 
            let combined = Set.union values nextValues  
            let gained = Set.difference combined values 
            if Set.isEmpty gained then 
                combined 
            else 
                loop (buttonPresses + 1) combined gained 
    let init = Set.empty |> Set.add 0
    loop 0 init init |> Set.toList |> List.sum    

let readText = 
    File.ReadAllText >> fun s -> s.Trim()

let tryMatch pattern create s = 
    let m = Regex.Match(s, pattern)
    if m.Success then
        Some <| create m.Groups 
    else
        None

let tryParseAppend = 
    tryMatch @"^\[(\d+)\]$" (fun g -> append (Group.get 1 g))

let tryParseMultiply = 
    tryMatch @"^\[\*(\d+)\]$" (fun g -> multiply (Group.get 1 g))

let tryParseDivide = 
    tryMatch @"^\[/(\d+)\]$" (fun g -> divide (Group.get 1 g))

let tryParseReplace = 
    tryMatch @"^\[(\d+)->(\d+)\]$" (fun g -> replace (Group.get 1 g) (Group.get 2 g))

let tryParseOct s = 
    if s = "[oct]" then Some oct else None 

let tryParseBksp s = 
    if s = "[bksp]" then Some bksp else None 

let parseButton s = 
    tryParseAppend s
    |> Option.orElse (tryParseMultiply s)
    |> Option.orElse (tryParseDivide s)
    |> Option.orElse (tryParseReplace s)
    |> Option.orElse (tryParseOct s)
    |> Option.orElse (tryParseBksp s)
    |> Option.defaultValue id 

let run fileName = 
    let text = readText fileName
    let buttons = text.Split " " |> Array.map (parseButton >> limit)
    solve ((<=) 3) buttons |> printfn "%d"
    solve (fun _ -> false) buttons |> printfn "%d"

run "input.txt"
