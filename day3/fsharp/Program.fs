
open System
open System.IO
open System.Text
open System.Collections.Generic

// split into lines?

let text = File.ReadAllText("../input.txt")
//let text = File.ReadAllLines("./day3/input.txt")

let c1 = text[0]



let visits = Dictionary<int * int, int>()

let deliverPresent (coord: int * int) =
    match visits.TryGetValue(coord) with
    | true, count -> visits[coord] <- count + 1
    | false, _ -> visits[coord] <- 1

let goNorth (coord : int * int) = 
    match coord with 
    | (x , y) -> (x, y - 1)


let goSouth (coord : int * int) = 
    match coord with 
    | (x , y) -> (x, y + 1)

let goEast (coord : int * int) = 
    match coord with 
    | (x , y) -> (x + 1, y)

let goWest (coord : int * int) = 
    match coord with 
    | (x , y) -> (x - 1, y)

exception CharacterNotRecognised of char

let mutable santa = (0,0)

let deliver1 () = 
    santa <- (0,0)
    deliverPresent santa    
    for ch in text do
        match ch with
        | '^' -> santa <- goNorth santa
        | '>' -> santa <- goEast santa
        | 'v' -> santa <- goSouth santa
        | '<' -> santa <- goWest santa
        | _ -> ()
        deliverPresent santa 

let _ = deliver1 ()
let _ = visits
let vals = visits.Values

//let greaterOnce = Seq.filter (fun count -> count > 1) vals
let countHouses = Seq.length vals

//let moves = [ (0, 0); (1, 0); (1, 0); (0, 0) ]
//for pos in moves do recordVisit pos
//printfn "Visits at (0, 0): %d" visits[(0, 0)] // 2
//printfn "Visits at (1, 0): %d" visits[(1, 0)] // 2






