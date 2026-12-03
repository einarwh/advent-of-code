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
    let set (grid : bool[,]) (x, y) value =
        Array2D.set grid y x value
    let getPositions (grid : bool[,]) =
        let w = width grid
        let h = height grid
        [for x in [0..w-1] do for y in [0..h-1] -> (x, y)]
    let getNeighbours (grid : bool[,]) (x, y) =
        let positions = [(x-1, y-1); (x, y-1); (x+1, y-1); (x-1,y); (x+1,y); (x-1, y+1); (x, y+1); (x+1, y+1)]
        positions |> List.choose (tryGet grid)
    let getRollCount (grid : bool[,]) (x, y) =
        getNeighbours grid (x, y) |> List.filter id |> List.length
    let fromNestedList (lst : bool list list) =
        let width = lst |> List.head |> List.length
        let height = lst |> List.length
        Array2D.init height width (fun y x -> lst |> List.item y |> List.item x)

let readLines = 
    File.ReadAllLines
    >> Array.filter (fun line -> line <> String.Empty)
    >> Array.toList

let checkSquare (g : bool[,]) (xLeft : int, yTop : int) (distance: int) = 
    let xRight = xLeft + distance 
    let yBottom = yTop + distance 
    Grid.get g (xLeft, yTop)
    && Grid.get g (xLeft, yBottom) 
    && Grid.get g (xRight, yTop) 
    && Grid.get g (xRight, yBottom)  

let checkSquareRotated (g : bool[,]) (x0 : int, y0 : int) (x1 : int, y1 : int) = 
    // printfn "check: %A %A" (x0, y0) (x1, y1)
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
    let isSquare = checks |> List.forall id
    if isSquare then 
        Some [ (x0, y0); (x1, y1); (x2, y2); (x3, y3) ]
    else 
        None
    
let getSquaresPos (g : bool[,]) (x, y) : int = 
    // printfn "%A" (x, y)
    if Grid.get g (x, y) then 
        let w = Grid.width g
        let h = Grid.height g 
        let xCount = w - (x + 1)
        let yCount = h - (y + 1)
        let count = min xCount yCount
        let range = [1 .. count] 
        let squares = range |> List.filter (checkSquare g (x, y)) |> List.length
        squares
    else 
        0

let getSquaresRotated (g : bool[,]) (x, y) : int = 
    if Grid.get g (x, y) then 
        // printfn "%A" (x, y)
        let w = Grid.width g
        let h = Grid.height g 
        let xs = [ x + 1 .. w - 1 ]
        let ys = [ y .. h - 1 ]
        let candidates = 
            [for x in xs do for y in ys -> (x, y)]
            |> List.choose (fun p -> if Grid.get g p then Some p else None)
        let squares = 
            candidates |> List.choose (checkSquareRotated g (x, y))
        // printfn "%A" squares
        squares |> List.length
    else 
        0

let run fileName = 
    let lines = readLines fileName
    let grid =
        lines |> List.map (fun s -> s |> Seq.toList |> List.map (fun ch -> ch = '#')) |> Grid.fromNestedList
    let positions = 
        Grid.getPositions grid 
    // let squareCounts = 
    //     positions |> List.map (getSquaresPos grid) |> List.sum 
    // squareCounts |> printfn "%A"
    let sqs = 
        positions |> List.map (getSquaresRotated grid) |> List.sum
    sqs |> printfn "%A"
    0

run "sample-rot-1a.txt"
run "sample-rot-1b.txt"
run "sample-rot-1c.txt"
run "sample-rot-1d.txt"
run "sample-rot-5.txt"
run "sample-rot-6a.txt"
run "sample-rot-6b.txt"
run "sample-rot-196.txt"
run "input.txt"
