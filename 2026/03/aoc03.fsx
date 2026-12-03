// Advent of Code 2026. Day 03: Foggy Forest.
// dotnet fsi aoc03.fsx

open System
open System.IO

module Grid =
    let width grid =
        Array2D.length2 grid
    let height grid =
        Array2D.length1 grid
    let get (grid : bool[,]) (x, y) =
        Array2D.get grid y x
    let tryGet (grid : bool[,]) (x, y) =
        if x < 0 || x >= width grid || y < 0 || y >= height grid then
            None
        else
            Some (get grid (x, y))
    let getPositions (grid : bool[,]) =
        let w = width grid
        let h = height grid
        [for x in [0..w-1] do for y in [0..h-1] -> (x, y)]
    let fromNestedList (lst : bool list list) =
        let width = lst |> List.head |> List.length
        let height = lst |> List.length
        Array2D.init height width (fun y x -> lst |> List.item y |> List.item x)

let readLines = 
    File.ReadAllLines
    >> Array.filter (fun line -> line <> String.Empty)
    >> Array.toList

let checkSquare (g : bool[,]) (x0 : int, y0 : int) (x1 : int, y1 : int) = 
    let dx = x1 - x0 
    let dy = y1 - y0 
    let x2, y2 = x1 - dy, y1 + dx 
    let x3, y3 = x2 - dx, y2 - dy 
    let checks = 
        [
            Grid.tryGet g (x0, y0) 
            Grid.tryGet g (x1, y1) 
            Grid.tryGet g (x2, y2) 
            Grid.tryGet g (x3, y3) 
        ] 
        |> List.map (Option.defaultValue false)
    if checks |> List.forall id then 
        Some [ (x0, y0); (x1, y1); (x2, y2); (x3, y3) ]
    else 
        None
    
let getSquares (allowRotations : bool) (g : bool[,]) (x, y) : int = 
    if Grid.get g (x, y) then 
        let w = Grid.width g
        let h = Grid.height g 
        let xs = [ x + 1 .. w - 1 ]
        let ys = 
            if allowRotations then [ y .. h - 1 ] else [ y .. y ]
        let candidates = 
            [for x in xs do for y in ys -> (x, y)]
            |> List.choose (fun p -> if Grid.get g p then Some p else None)
        let squares = 
            candidates |> List.choose (checkSquare g (x, y))
        squares |> List.length
    else 
        0

let solve allowRotations grid = 
    grid |> Grid.getPositions |> List.map (getSquares allowRotations grid) |> List.sum

let run fileName = 
    let lines = readLines fileName
    let grid =
        lines |> List.map (fun s -> s |> Seq.toList |> List.map (fun ch -> ch = '#')) |> Grid.fromNestedList
    grid |> solve false |> printfn "%d"
    grid |> solve true |> printfn "%d"

run "input.txt"
