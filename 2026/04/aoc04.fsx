// Advent of Code 2026. Day 04: Perilous Pier.
// dotnet fsi aoc04.fsx

open System
open System.IO

module String =
    let take n (s : string) = s.Substring(0, n)
    let skip n (s : string) = s.Substring n

let readLines = 
    File.ReadAllLines
    >> Array.filter (fun line -> line <> String.Empty)
    >> Array.toList

let tryMerge pattern str = 
    let rec loop acc pairs = 
        match pairs with 
        | [] -> new String (acc |> List.rev |> List.toArray) |> Some 
        | (a, b) :: rest -> 
            if a = b then loop (a :: acc) rest 
            else 
                if a = '?' then loop (b :: acc) rest 
                else if b = '?' then loop (a :: acc) rest 
                else None
    [ 0 .. String.length pattern - 1 ] 
    |> List.map (fun i -> pattern[i], if i < String.length str then str[i] else '?')
    |> loop []

let tryMatch n str = 
    let rec loop pattern s = 
        match tryMerge pattern s with 
        | Some p -> 
            if String.length s <= String.length pattern then 
                true 
            else 
                loop p (s.Substring (String.length pattern))
        | None -> 
            false 
    loop (String.take n str) (String.skip n str)

let findPattern str = 
    let rec loop n =
        if n > String.length str then failwith "?"
        if tryMatch n str then n 
        else loop (n + 1)
    loop 1 

let run fileName = 
    let lines = readLines fileName
    lines |> List.map findPattern |> List.sum |> printfn "%d"
    lines |> String.concat "" |> findPattern |> printfn "%d"

run "input.txt"
