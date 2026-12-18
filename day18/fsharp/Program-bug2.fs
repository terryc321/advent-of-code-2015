
(* *)
open System.IO
open System.Text

#if INTERACTIVE
fsi.PrintLength <- System.Int32.MaxValue
fsi.PrintDepth <- System.Int32.MaxValue
#endif


(*
typical advent code I/O stuff 
// let examplePath = Path.Combine(__SOURCE_DIRECTORY__, "..", "example.txt")
// let meInputPath = Path.Combine(__SOURCE_DIRECTORY__, "..", "me.txt")

let text = File.ReadAllText("./input")
let sits = File.ReadLines(path)
    |> Seq.map (fun (x : string) -> x.Split(' ') ) 
    |> Seq.toArray
*)

let inputPath = Path.Combine(__SOURCE_DIRECTORY__, "..", "input.txt")
let examplePath = Path.Combine(__SOURCE_DIRECTORY__, "..", "example.txt")

let readGrid (path : string)  = 
  let lines = 
    File.ReadLines(path)
    |> Seq.toArray
  let cols = lines[0].Length
  let rows = lines.Length 
  let arr = Array2D.create rows cols true 
  let mutable y = 0 
  let mutable x = 0
  for line in lines do   
    printfn $" line {line} "
    x <- 0
    for ch in line do 
        let bit = if ch = '#' then true else false
        arr[y,x] <- bit
        x <- x + 1 
    y <- y + 1 
  arr 

let arr = readGrid inputPath 

let exArr = readGrid examplePath 

(* 0 .. 99 , 0 .. 99 
based on ocaml so ROW COLUMN    Y,X    -- dont ask --  rather than COLUMN ROW  X,Y 
arr[0,0] <- 'a'

grid.GetLength(0)  // 100 rows
grid.GetLength(1)  // 100 columns


// lets fill the initial array 
let _ = let mutable y = 0 
        let mutable x = 0
        for line in lines do           
          x <- 0
          for ch in line do 
              let bit = if ch = '#' then true else false
              arr[y,x] <- bit
              x <- x + 1 
          y <- y + 1 
*)


// lets dump generated array out 
let showGrid (g : bool array2d) = 
  let rows = g.GetLength(0)  // 100 rows 
  let cols = g.GetLength(1)  // 100 columns
  printfn ""
  for row = 0 to (rows - 1) do 
   for col = 0 to (cols - 1) do 
     if g[row,col] then printf "#" else printf "."
   printfn ""



// read - write diff checks ok 

let omni (g : bool array2d ) (row : int) (col : int) : bool = 
  let rows = g.GetLength(0)  // 100 rows 
  let cols = g.GetLength(1)  // 100 columns
  if col > (cols - 1) then false 
  elif col  < 0 then false 
  elif row  > (rows - 1) then false 
  elif row  < 0 then false 
  else g[row,col]

let neighbour ( g : bool array2d ) ( row : int ) ( col : int ) : int = 
    let mutable tot : int = 0 
    for i = -1 to 1 do 
        for j = -1 to 1 do 
           if i = 0 && j = 0 then () 
           else let x = col + i 
                let y = row + j
                if omni g y x then tot <- tot + 1 
    tot 
 
                
let diffgrid (g : bool array2d) (g2 : bool array2d) : int = 
  let rows = g.GetLength(0)  // 100 rows 
  let cols = g.GetLength(1)  // 100 columns
  let mutable tot = 0
  for row = 0 to (rows - 1) do 
   for col = 0 to (cols - 1) do 
     if g[row,col] = g2[row,col] then () else tot <- tot + 1 
  tot 


    

(* 
copy initial grid g into arr 
because mutating arr local grid inside nextGrid we have to be careful to check neighbours of 
grid {g} passed in 
rather than grid { arr}

*)

let nextGrid (g : bool array2d) : bool array2d = 
    let rows : int = g.GetLength(0)  // 100 rows 
    let cols : int = g.GetLength(1)  // 100 columns
    let rlim : int = rows - 1 
    let clim : int = cols - 1 
    let arr2 = Array2D.create rows cols false
    let mutable out : bool = false

    let condition1 (row : int) (col : int) (nc : int) : bool = 
        let square = g[row,col]
        let nc23 = nc = 2 || nc = 3 
        printfn $" square at {row},{col} is {square}"
        printfn $" nc {nc} : nc = 2 ? {nc = 2} : nc = 3 ? {nc = 3} : nc23 {nc23} "
        (g[row,col]) && ((nc = 2) || (nc = 3))

    let condition2 (row : int) (col : int) (nc : int) : bool = 
         (not (g[row,col])) && (nc = 3)
    for row = 0 to rlim do          
         for col = 0 to clim do 
           arr2[row,col] <- g[row,col] 
    for row = 0 to rlim do          
         for col = 0 to clim do 
           // printfn $"nextgrid loop {row} {col}"
           let nc = neighbour g row col 
           printfn $""
           printfn $"Examining condition outcome for square row={row} , col={col}"           
           if (condition1 row col nc) then out <- true else out <- false
           if (condition2 row col nc) then out <- true else out <- false 

           if arr2[row,col] then printfn $"ON : {row},{col} has {nc} neighbours - condition1 {condition1} - outcome {out}"
           if not arr2[row,col] then printfn $"OFF : {row},{col} has {nc} neighbours - condition2 {condition2} outcome {out}"
           
           if out then arr2[row,col] <- true else arr2[row,col] <- false

           (*
           match condition1 row col nc with 
           | true -> () 
           | false -> (arr2[row,col] <- false)
           match condition2 row col nc with 
           | true -> ()
           | false -> (arr2[row,col] <- false )
           *)
    arr2 


let rec steps (g :bool array2d) (lim : int) : bool array2d = 
    if lim < 1 then g else steps (nextGrid g) (lim - 1)


(*

exArr |> showGrid;;

.#.#.#
...##.
#....#
..#...
#.#..#
####..


exArr |> nextGrid |> showGrid;;
OFF : 0,0 has 1 neighbours - outcome False
ON : 0,1 has 0 neighbours - outcome False
OFF : 0,2 has 3 neighbours - outcome True
ON : 0,3 has 2 neighbours - outcome False   ..... should be True ??
OFF : 0,4 has 4 neighbours - outcome False
ON : 0,5 has 1 neighbours - outcome False
OFF : 1,0 has 2 neighbours - outcome False
OFF : 1,1 has 2 neighbours - outcome False
OFF : 1,2 has 3 neighbours - outcome True
ON : 1,3 has 2 neighbours - outcome False
ON : 1,4 has 4 neighbours - outcome False
OFF : 1,5 has 3 neighbours - outcome True
ON : 2,0 has 0 neighbours - outcome False
OFF : 2,1 has 2 neighbours - outcome False
OFF : 2,2 has 2 neighbours - outcome False
OFF : 2,3 has 3 neighbours - outcome True
OFF : 2,4 has 3 neighbours - outcome True
ON : 2,5 has 1 neighbours - outcome False
OFF : 3,0 has 2 neighbours - outcome False
OFF : 3,1 has 4 neighbours - outcome False
ON : 3,2 has 1 neighbours - outcome False
OFF : 3,3 has 2 neighbours - outcome False
OFF : 3,4 has 2 neighbours - outcome False
OFF : 3,5 has 2 neighbours - outcome False
ON : 4,0 has 2 neighbours - outcome False
OFF : 4,1 has 6 neighbours - outcome False
ON : 4,2 has 4 neighbours - outcome False
OFF : 4,3 has 4 neighbours - outcome False
OFF : 4,4 has 2 neighbours - outcome False
ON : 4,5 has 0 neighbours - outcome False
ON : 5,0 has 2 neighbours - outcome False
ON : 5,1 has 4 neighbours - outcome False
ON : 5,2 has 3 neighbours - outcome False
ON : 5,3 has 2 neighbours - outcome False
OFF : 5,4 has 2 neighbours - outcome False
OFF : 5,5 has 1 neighbours - outcome False

..#...
..#..#
...##.
......
......
......
val it: unit = ()


*)
           
    


 









