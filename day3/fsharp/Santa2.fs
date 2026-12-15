
module Santa 

open System
open System.IO
open System.Text
open System.Collections.Generic

// split into lines?

let text = File.ReadAllText("../input.txt")


type SantaTracker() =
    // Internal state
    let counts = Dictionary<int * int, int>()

    do
        santa <- (0,0)
        MoveTo santa    


    // Method 1: pass a character in and perform an action
    member _.MoveTo (coord: int * int) =
    match visits.TryGetValue(coord) with
    | true, count -> visits[coord] <- count + 1
    | false, _ -> visits[coord] <- 1
    
    // Method 2: return a count based on characters seen
    member _.GetCount() : int = visits.Values

    member _.GoNorth (coord : int * int) = 
        match coord with 
        | (x , y) -> (x, y - 1)

    member _.GoSouth (coord : int * int) = 
        match coord with 
        | (x , y) -> (x, y + 1)

    member _.GoEast (coord : int * int) = 
        match coord with 
        | (x , y) -> (x + 1, y)

    member _.GoWest (coord : int * int) = 
        match coord with 
        | (x , y) -> (x - 1, y)



let visits = Dictionary<int * int, int>()

let deliverPresent (coord: int * int) =
    match visits.TryGetValue(coord) with
    | true, count -> visits[coord] <- count + 1
    | false, _ -> visits[coord] <- 1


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






