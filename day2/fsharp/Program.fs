
open System.IO
open System.Text

// split into lines?

//let text = File.ReadAllText("./input.txt")
let text = File.ReadAllLines("./input.txt")


let splitx = fun (x:string) -> x.Split('x')
let _ = splitx "123"

// split by "x"
// convert to numbers 

let int_splitx (s:string) = 
    Array.map int (splitx s)

// test case
let c = int_splitx "123x456x789"

// input
let nums = Array.map int_splitx text

let c2 = Array.min [|1 ; 2 ; 3 |]
let c3 = Array.max [|1 ; 2 ; 3 |]

let c4 = Array.reduce (*) [|1 ; 2 ; 3 |]

// part one

let present (arr: int array) : int= 
    let len = arr[0]
    let wid = arr[1]
    let hgt = arr[2]
    let mins = Array.sort arr 
    let a = mins[0]
    let b = mins[1]
    let c = mins[2]
    let wrap = (2*len*wid) + (2*wid*hgt) + (2*hgt*len)
    let area = a * b
    wrap + area

let v1 =present [|2;3;4|]    
let v2 =present [|1;1;10|]    

let wrapped_nums = Array.map present nums
let total = Array.reduce (+) wrapped_nums

let part1 = total
//val part1: int = 1606483


// part two 

let present2 (arr: int array) : int= 
    let mins = Array.sort arr 
    let a = mins[0]
    let b = mins[1]
    let c = mins[2]
    let wrap = (2*a) + (2*b)
    let ribbon = a * b * c
    wrap + ribbon

let c5 =present2 [|2;3;4|]
let c6=present2 [|1;1;10|]

let wrapped_nums2 = Array.map present2 nums
let total2 = Array.reduce (+) wrapped_nums2

let part2 = total2
//val part2: int = 3842356