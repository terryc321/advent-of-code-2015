

open System.IO
open System.Text


let inputPath = Path.Combine(__SOURCE_DIRECTORY__, "..", "input.txt")

let text = File.ReadLines(inputPath)
//Seq.length text
// 300 items

//text.[0] ... cant index into a sequence ?

let decipher (s: string) : string array = s.Split (' ')

// have we given up on parsing input for favor of regular expression and split matches 
let textItems = Seq.map decipher text 

// ((fun x-> x + 1) 5)

// how do we have TURNOFF IGNORE TURNOFF TOGGLE 
type Coord = int * int

type Command =
    | TURNOFF of Coord * Coord
    | TURNON of Coord * Coord
    | TOGGLE of Coord * Coord
    | IGNORE

let cc = Coord (2,3)
let a = TOGGLE ((Coord (2,3)) , (Coord (4,5)))

//[| 123 ; 456 |]

exception BadConvertException of int array 


let cnvt (s:string) : Coord = 
    let arr = Array.map int (s.Split(','))
    match arr with 
    | [| x ; y |] -> Coord (x,y)
    | _ -> raise (BadConvertException arr)

// cnvt "123,456"

exception BadStringArrayException of string array 


let changer xs = 
    match xs with 
    | [|"turn" ; "off" ; s1 ; "through" ; s2|] -> 
        let c1 : Coord = cnvt s1
        let c2 : Coord = cnvt s2
        TURNOFF (c1,c2)
    | [|"turn" ; "on" ; s1 ; "through" ; s2  |] -> 
        let c1 : Coord = cnvt s1
        let c2 : Coord = cnvt s2
        TURNON (c1,c2)
    | [|"toggle" ; s1 ; "through" ; s2 |] -> 
        let c1 : Coord = cnvt s1
        let c2 : Coord = cnvt s2
        TOGGLE (c1,c2)
    | _ -> raise (BadStringArrayException (xs))


let textItems2 = Seq.map changer textItems 

//textItems2 

// 4 rows (y: 0..3), 5 cols (x: 0..4), initialized to 0
let grid : bool array2d = Array2D.create 1000 1000 false

let getxy (x:int) (y:int) : bool = grid[y,x]

// bit pernicky on space between grid[y,x] and grid[y,x]
let setxy (x:int) (y:int) (z : bool) : unit = 
    grid[y,x] <- z 
    //printf $"setting grid({y},{x}) to {z} : check {grid[y,x]}\n"


// all initially off
let reset () = 
    for y= 0 to 999 do 
        for x = 0 to 999 do 
            //printf $"x = {x} : y = {y}\n"
            grid[y,x] <- false 

let _ = reset ()            

let act c1 c2 f = 
    match (c1,c2) with 
    | ((x,y),(x2,y2)) -> 
            for a = x to x2 do
                for b = y to y2 do
                    f a b

let turnoff (x:int) (y:int) : unit = 
    setxy x y false 

let turnon (x:int) (y:int) : unit = 
    setxy x y true

let toggle (x:int) (y:int) : unit = 
    if getxy x y then turnoff x y 
    else turnon x y 

exception BadCommandException 

let myrun () = 
    for cmd in textItems2 do 
        match cmd with 
        | TURNOFF (c1,c2) -> 
            do 
                //printfn $"turning off {c1} to {c2}"
                act c1 c2 turnoff         
        | TURNON (c1,c2) -> 
            do  
                //printfn $"turning on {c1} to {c2}"
                act c1 c2 turnon
        | TOGGLE (c1,c2) -> 
            do 
                //printfn $"toggling {c1} to {c2}"
                act c1 c2 toggle
        | _ -> raise (BadCommandException)

let _ = reset ()
let _ = myrun ()

//grid
//grid[0,0] <- true
//grid[0,0]
//grid[1,0]
// huh ??

let countLit () : int = 
    let mutable tot = 0
    for y= 0 to 999 do 
        for x = 0 to 999 do 
            if grid[y,x] = true then tot <- tot + 1 else ()
    tot

let part1 = countLit ()
printfn $"we counted {part1} lit \n"

// part 2 


// 4 rows (y: 0..3), 5 cols (x: 0..4), initialized to 0
let grid2 : int array2d = Array2D.create 1000 1000 0

let getxy2 (x:int) (y:int) : int = grid2[y,x]

let setxy2 (x:int) (y:int) (z : int) : unit = 
    grid2[y,x] <- z 
    

// all initially off
let reset2 () = 
    for y= 0 to 999 do 
        for x = 0 to 999 do 
            //printf $"x = {x} : y = {y}\n"
            grid2[y,x] <- 0

let act2 c1 c2 f = 
    match (c1,c2) with 
    | ((x,y),(x2,y2)) -> 
            for a = x to x2 do
                for b = y to y2 do
                    f a b

// TODO
let turnoff2 (x:int) (y:int) : unit = 
    setxy2 x y ((getxy2 x y) - 1)
    if (getxy2 x y) < 0 then setxy2 x y 0

// TODO
let turnon2 (x:int) (y:int) : unit = 
    setxy2 x y (1 + (getxy2 x y))

// TODO
let toggle2 (x:int) (y:int) : unit = 
    setxy2 x y (2 + (getxy2 x y))



exception BadCommandException2 

let myrun2 () = 
    for cmd in textItems2 do 
        match cmd with 
        | TURNOFF (c1,c2) -> 
            do 
                //printfn $"turning off {c1} to {c2}"
                act2 c1 c2 turnoff2         
        | TURNON (c1,c2) -> 
            do  
                //printfn $"turning on {c1} to {c2}"
                act2 c1 c2 turnon2
        | TOGGLE (c1,c2) -> 
            do 
                //printfn $"toggling {c1} to {c2}"
                act2 c1 c2 toggle2
        | _ -> raise (BadCommandException2)

let _ = reset2 ()
let _ = myrun2 ()

let countLit2 () : int = 
    let mutable tot = 0
    for y= 0 to 999 do 
        for x = 0 to 999 do 
            tot <- tot + grid2[y,x]
    tot

let part2 = countLit2 ()
printfn $"PART2 : we counted {part2} lit \n"






(*
//textItems2

// "1 2 3 4".Split(' ')

//text
//Seq.Length text

// 4 rows (y: 0..3), 5 cols (x: 0..4), initialized to 0
let grid = Array2D.zeroCreate<int> 1000 1000

// Write and read cells
grid[1, 2] <- 42
let v = grid[1, 2] // 42

// Dimensions
let rows = Array2D.length1 grid // 4
let cols = Array2D.length2 grid // 5

// grid

// grid[1,2]

// test
*)



