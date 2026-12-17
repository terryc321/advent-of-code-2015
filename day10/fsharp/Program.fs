

open System.IO
open System.Text

// is a string the right data structure for this 
let input = "1113222113"

// each digit replaced with <count> <digit>
// 111 becomes <3><1>  there are three (3) ones (1)  = 31 

// use a list and reverse it each time ?
// use an array , but how big should it be ? 

// convert character string to a list of ints then reverse them 
let cnvt (s:string)  = 
    let mutable res = [] 
    let len = s.Length
    for i = 0 to (len - 1) do 
        let ch : int = (int s[i]) - (int '0')
        res <- ch :: res 
    List.toArray (List.rev res)

let a = cnvt input 

(*
//printfn $" i= {i} : value = {s[i]}"

// fc : functional counter 
// let rec fc (s : int array) (i : int) = 
//     let len = s.Length
//     for i = i to (len - 1) do 

        
before we have got anything 
atleast know i is in range of string 

i need to know if this is one a kind - ie no more or if next character is 

or we could (n i) format 


let bilbo (s : int array) = 
    let len = s.Length 
    let rec f1 (i : int) (v : int) (c : int) =
        if i >= len then () 
        else 
             if s[i] = v then f1 (i + 1) v (c + 1)
             else  printfn $"{c} {v}"
                   f0 i
    and f0 (i : int) =  
        if i >= len then () 
        else let si = s[i] 
             f1 (i + 1) si 1 
    f0 0  

let v1 = bilbo (cnvt input)


let bilbo2 (s : string) = 
    let len = s.Length
    let c2i c = (int c) - (int '0')
    let mutable res = []
    let rec f1 (i : int) (v : int) (c : int) =
        if i >= len then  (printfn $"{c} {v}" ;
                           res <- (c,v) :: res )
        else let si = c2i s[i]        
             if si = v then f1 (i + 1) v (c + 1)
             else  res <- (c , v) :: res 
                   printfn $"{c} {v}"
                   f0 i
    and f0 (i : int) =  
        if i >= len then () 
        else let si = c2i s[i] 
             f1 (i + 1) si 1 
    f0 0  
    List.rev res 

// convert input string "1113222113" 
// val it: (int * int) list = [(3, 1); (1, 3); (3, 2); (2, 1); (1, 3)]
let v1 = bilbo2 input

whats the algorithm ? 









*)



// assume all int lists are just that , no c2i conversions going on 

// string to list 
let charsToInts s = 
  Seq.toList s
  |> List.map (fun c -> (int c) - (int '0'))


let entry1 (xs : int list) =     
    let mutable res = []
    let rec f1 (xs : int list) (v : int) (c : int) =
        match xs with 
        | [] -> (//printfn $"{c} {v}" ; 
                res <- (c,v) :: res )
        | si :: tl -> if si = v then f1 tl v (c + 1)
                      else  res <- (c , v) :: res 
                            //printfn $"{c} {v}"
                            f0 (si :: tl)
    and f0 (xs : int list) =  
        match xs with 
        | [] -> () 
        | [v] -> res <- (1,v) :: res 
        | si :: tl -> f1 tl si 1                 
    f0 xs 
    List.rev res 

let in1 = entry1 (charsToInts input)
// val in1: (int * int) list = [(3, 1); (1, 3); (3, 2); (2, 1); (1, 3)]

(* 
flatlist - this is not tail recursive and will blow the stack on f#

let rec flatList (xs : (int * int) list) : int list  = 
    match xs with 
    |  [] -> [] 
    | (ct , v) :: tl -> ct :: v :: (flatList tl)

*)

// use an accumulator 

let flatList xs = 
    let rec foo xs acc = 
        match xs with 
        | [] -> acc 
        | (ct , v) :: tl -> foo tl (v :: ct :: acc)
    let tmp = foo xs [] 
    List.rev tmp 




let in2 = flatList in1 

let in3 = entry1 in2 

//let crunch xs = entry1 (flatList xs)

(*

1 becomes 11 (1 copy of digit 1).
11 becomes 21 (2 copies of digit 1).
21 becomes 1211 (one 2 followed by one 1).
1211 becomes 111221 (one 1, one 2, and two 1s).
111221 becomes 312211 (three 1s, two 2s, and one 1).

*)

let t1 = entry1 (charsToInts "1")
let t2 = entry1 (charsToInts "11")
let t3 = entry1 (charsToInts "21")
let t4 = entry1 (charsToInts "1211")
let t5 = entry1 (charsToInts "111221")


let crunch (s:string) (i : int) = 
    let xs : int list = charsToInts s 
    let rec foo (xs : int list) (j : int) =        
        if j >= i then xs 
         else (let pairs = entry1 xs ;
               foo (flatList pairs) (j + 1))
    foo xs 0


let s1 = crunch "1" 1
let s2 = crunch "11" 1
let s3 = crunch "21" 1 
let s4 = crunch "1211" 1 
let s5 = crunch "111221" 1

let inp1 = crunch input 1
let inp2 = crunch input 2
let inp3 = crunch input 3
let inp4 = crunch input 4
let inp5 = crunch input 5

let inp40 = crunch input 40
let part1 = inp40.Length 

let inp50 = crunch input 50
let part2 = inp50.Length 

// cool 
(*

val inp40: int list =
  [3; 1; 1; 3; 1; 1; 2; 2; 2; 1; 1; 3; 1; 1; 1; 2; 3; 1; 1; 3; 3; 2; 1; 1; 1;
   2; 1; 3; 1; 2; 2; 1; 1; 2; 3; 1; 1; 3; 1; 1; 1; 2; 3; 1; 1; 2; 1; 1; 1; 3;
   3; 1; 1; 2; 1; 1; 1; 3; 1; 2; 2; 1; 1; 2; 1; 3; 2; 1; 1; 3; 1; 2; 1; 1; 1;
   3; 2; 2; 2; 1; 1; 2; 3; 1; 1; 3; 1; 1; 2; 2; 1; 1; 1; 2; 1; 3; 1; 2; 2; 1;
   ...]

val part1: int = 252594

val inp50: int list =
  [1; 3; 2; 1; 1; 3; 2; 1; 3; 2; 2; 1; 1; 3; 3; 1; 1; 2; 1; 3; 2; 1; 2; 3; 1;
   2; 3; 1; 1; 2; 1; 1; 1; 3; 1; 1; 2; 2; 2; 1; 1; 2; 1; 3; 2; 1; 1; 3; 3; 1;
   1; 2; 1; 3; 2; 1; 1; 2; 3; 1; 2; 3; 2; 1; 1; 2; 3; 1; 1; 3; 1; 1; 2; 2; 2;
   1; 1; 2; 1; 1; 1; 3; 1; 2; 2; 1; 1; 3; 1; 1; 1; 2; 3; 1; 1; 3; 3; 2; 2; 1;
   ...]
val part2: int = 3579328


*)    
