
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
        // printfn $" square at {row},{col} is {square}"
        // printfn $" nc {nc} : nc = 2 ? {nc = 2} : nc = 3 ? {nc = 3} : nc23 {nc23} "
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
           // printfn $""
           // printfn $"Examining condition outcome for square row={row} , col={col}" 
          
           match arr2[row,col] with
           | true ->   (let c1 = condition1 row col nc ;
                       if c1 then out <- true else out <- false )
           | false ->  (let c2 = condition2 row col nc  ;         
                       if c2 then out <- true else out <- false )

           // if arr2[row,col] then printfn $"ON : {row},{col} has {nc} neighbours - condition1 {condition1 row col nc} - outcome {out}"
           // if not arr2[row,col] then printfn $"OFF : {row},{col} has {nc} neighbours - condition2 {condition2 row col nc} outcome {out}"
           
           if out then arr2[row,col] <- true else arr2[row,col] <- false
    arr2 




let rec steps (lim : int) (g :bool array2d) : bool array2d = 
    if lim < 1 then g else steps (lim - 1) (nextGrid g) 


let countLights (g : bool array2d) = 
  let rows = g.GetLength(0)  
  let cols = g.GetLength(1)  
  let mutable tot = 0 
  for row = 0 to (rows - 1) do 
   for col = 0 to (cols - 1) do 
     if g[row,col] then tot <- tot + 1 
  tot


let part1out = arr |> steps 100 |> showGrid

let part1 = arr |> steps 100 |> countLights 


// solved part1 

