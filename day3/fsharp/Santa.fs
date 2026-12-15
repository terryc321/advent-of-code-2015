
open System
open System.IO
open System.Text
open System.Collections.Generic

// split into lines?

let text = File.ReadAllText("../input.txt")

type Coord = int * int

type SantaTracker() =
    // Internal state
    let mutable santa = (0,0)
    let visits = Dictionary<int * int, int>()

    member c.Init () = 
        santa <- (0,0)
        c.Deliver santa        

    // Method 1: pass a character in and perform an action
    member _.Deliver (coord: Coord) =
        match visits.TryGetValue(coord) with
        | true, count -> visits[coord] <- count + 1
        | false, _ -> visits[coord] <- 1
        
    // Method 2: return a count based on characters seen
    member _.GetCount() = visits.Values

    member _.GetVisits() = visits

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

    member c.Feed (ch : char) = 
        do
            match ch with
            | '^' -> santa <- c.GoNorth santa
            | '>' -> santa <- c.GoEast santa
            | 'v' -> santa <- c.GoSouth santa
            | '<' -> santa <- c.GoWest santa
            | _ -> ()
            c.Deliver santa 



let s1 = SantaTracker()
let s2 = SantaTracker()
let mutable i = 0
let advance c =     
    do
        if i % 2 = 0 then s1.Feed(c) else s2.Feed(c)    
        i <- i + 1

for ch in text do
    match ch with
            | '^' -> advance(ch)
            | '>' -> advance(ch)
            | 'v' -> advance(ch)
            | '<' -> advance(ch)
            | _ -> ()            

s1.GetCount ()
s2.GetCount ()

// how many houses receive atleast one present 
// can we join two dictionaries

s1.GetVisits()
s2.GetVisits()

// if any key of s2 is in s1 then it has already been counted
// if key is new in s2 then we add that to the total
let merge = 
    let d1 = s1.GetVisits()
    let d2 = s2.GetVisits()
    let mutable total = d1.Count
    for kvp in d2 do
        let key = kvp.Key
        if d1.ContainsKey(key) then ()
        else total <- total + 1 
    total



(* 
AI slop - it didnt work
let mergeOverwrite (dict1: Dictionary<int * int, int>) (dict2: Dictionary<int * int, int>) =
    let merged = Dictionary<int * int, int>(dict1)
    // key value pair
    for kvp in dict2 do
        merged[kvp.Key] <- kvp.Value
    merged
let merge = mergeOverwrite(s1.GetVisits() , s2.GetVisits()) 
 *)
