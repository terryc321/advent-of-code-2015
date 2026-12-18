

(* *)
open System.IO
open System.Text

#if INTERACTIVE
fsi.PrintLength <- System.Int32.MaxValue
fsi.PrintDepth <- System.Int32.MaxValue
#endif

(*

put publishAot true in fsproject file
.fsproj 
---------------
<Project Sdk="Microsoft.NET.Sdk">

  <PropertyGroup>
    <OutputType>Exe</OutputType>
    <TargetFramework>net10.0</TargetFramework>
    <PublishAot>true</PublishAot>
    <OptimizationPreference>Speed</OptimizationPreference>
  </PropertyGroup>

</Project>

---------------
    <OptimizationPreference>Speed</OptimizationPreference>
    <OptimizationPreference>Size</OptimizationPreference>
----------------
compile with 
  dotnet publish -c Release -r linux-x64
---------------


typical advent code I/O stuff 
// let examplePath = Path.Combine(__SOURCE_DIRECTORY__, "..", "example.txt")
// let meInputPath = Path.Combine(__SOURCE_DIRECTORY__, "..", "me.txt")

let text = File.ReadAllText("./input")
let sits = File.ReadLines(path)
    |> Seq.map (fun (x : string) -> x.Split(' ') ) 
    |> Seq.toArray

let inputPath = Path.Combine(__SOURCE_DIRECTORY__, "..", "input.txt")
let examplePath = Path.Combine(__SOURCE_DIRECTORY__, "..", "example.txt")
*)

(* 
The first Elf (number 1) delivers presents to every house: 1, 2, 3, 4, 5, ....
The second Elf (number 2) delivers presents to every second house: 2, 4, 6, 8, 10, ....
Elf number 3 delivers presents to every third house: 3, 6, 9, 12, 15, ....

There are infinitely many Elves, numbered starting with 1. Each Elf delivers presents equal to ten times his or her number at each house.

*)


(*
//forgot here i recompute workload over and over , the check should be inside house routine itself

let house (n : int) : int = 
  let mutable tot = 0 
  // start = 1 step = 1 implied  stop = n 
  for elf in 1 .. n do 
    //printfn $"elf {elf}"
    // start=elf step=elf stop= n 
    for i in elf .. elf .. n do 
        //printfn $"elf {elf} visits {i} "
        if i = n then ( //printfn $"elf {elf} visits {i} " 
                      tot <- tot + elf * 10 )
  tot


let brute () : int = 
    let mutable i = 1 
    let mutable keepLook = true
    while keepLook do 
        if house i >= puzzleInput then (printfn $"found answer at house number {i}" ;
                                      keepLook <- false)
        i <- i + 1 
    i
*)
// time a brute force search using sequential
// this should be an easily parallelizable search surely


(* totally no no no no no no no no 
every prime house number will get 1 and itself p as presents 
  10 * (1 + p)
 
  so 3 will get 40
  so 5 will get 60
  so 7 will get 80 
  so 13 will get 140 


House 1 got 10 presents.
House 2 got 30 presents.
House 3 got 40 presents.
House 4 got 70 presents.
House 5 got 60 presents.
House 6 got 120 presents.
House 7 got 80 presents.
House 8 got 150 presents.
House 9 got 130 presents.

lets look at house 6 , it has factors 1 2 3 6 so 10 * ( 1 + 2 + 3 + 6 )   or 120 

if our puzzle input is 34_000_000 we are looking for a 
 number with factors that total to 3_400_00

 primality some combination of 2 , 3 


*)


let puzzleInput = 34_000_000

let modifiedPuzzleInput = puzzleInput / 10 


let factors n =
    [ for i in 1..int (sqrt (float n)) do
        if n % i = 0 then
            yield i
            if i <> n / i then yield n / i ]
    |> List.reduce ( + ) 
    |> fun x -> x * 10

let houseFast n =     [ for i in 1..int (sqrt (float n)) do
                        if n % i = 0 then
                            yield i
                            if i <> n / i then yield n / i ]
                      |> List.reduce ( + ) 


let brute () : int = 
    let mutable n = 1 
    let mutable found = false
    while not found do 
        if houseFast n >= modifiedPuzzleInput then (printfn $"solution found {n}" ;
                                                  found <- true )
        else n <- n + 1 
    n


let bruteAll () : int = 
    let mutable n = 1 
    let mutable found = false
    while not found do 
        if houseFast n >= modifiedPuzzleInput then (printfn $"solution found {n}" ;
                                                  n <- n + 1)
        else n <- n + 1 
    n



(*
even in just the f# fsi interactive interpreter , finds the answer in under a second

> brute () 
solution found 786240
Real: 00:00:01.496, CPU: 00:00:01.553, GC gen0: 7, gen1: 1, gen2: 0
val it: int = 786240

*)



(*

exception HouseFoundException of int



let test (n2:int) (n : int) : int = 
  // start = 1 step = 1 implied  stop = n 
  try  
        let mutable tot = 0  
        for elf in 1 .. n2 do 
            //printfn $"elf {elf}"
            // start=elf step=elf stop= n 
            
            tot <- 0 // own sanity 
            for i in elf .. elf .. n2 do 
                //printfn $"elf {elf} visits {i} "
                if i = n then ( printfn $"elf {elf} visits {i} " ;
                              tot <- tot + i * 10 )
            if tot >= puzzleInput then raise (HouseFoundException n)
        tot 
  with 
  | HouseFoundException h -> 
      printfn $"found house {h}"
      h 
  | ex -> 
      printfn $" other exception {ex.Message}"
      0


let house () : int = 
  // start = 1 step = 1 implied  stop = n 
  try   
      let mutable n = 786200
      while true do 
        n <- n + 1 // get a bigger overall picture 
        if n % 1000 = 0 then printfn $"n at {n}"
        for elf in 1 .. (n + 1) do 
            //printfn $"elf {elf}"
            // start=elf step=elf stop= n 
            let mutable tot = 0 
            tot <- 0 // own sanity 
            for i in elf .. elf .. (n + 1) do 
                //printfn $"elf {elf} visits {i} "
                if i = n then ( //printfn $"elf {elf} visits {i} " 
                              tot <- tot + elf * 10 )
            if tot >= puzzleInput then raise (HouseFoundException n)
      0
  with 
  | HouseFoundException h -> 
      printfn $"found house {h}"
      h 
  | ex -> 
      printfn $" other exception {ex.Message}"
      0


[<EntryPoint>]
let main argv =
    house ()
    0
*)



