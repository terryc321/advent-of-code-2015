
(* *)
open System.IO
open System.Text

#if INTERACTIVE
fsi.PrintLength <- System.Int32.MaxValue
fsi.PrintDepth <- System.Int32.MaxValue
#endif


// fit 25 litres for ex2 
let ex2 : int list = 
  [20; 15; 10; 5; 5] 


// fit 150 litres egg-nog for in2
let in2 : int list = 
   [ 33; 14; 18; 20; 45; 35; 16; 35; 1; 13; 18; 13; 50; 44; 48; 6; 24; 41; 30; 42]

printfn $" inlist = {in2}"  
printfn $" exlist = {ex2}"  

(* 

iterating over a list of values , i choose to pick that one out and recurse 
i can have two lists - list1 list2
if i choose not to take item from list1 i put it onto list2 
     ex2                  other 
    [20;15;10 ; 5; 5]     [] 

recurse 
 take or leave                 
     ex2               other   chosen 
  [20;15;10 ; 5; 5]     []       [] 
    [15;10;5;5]         []       [20] taken 20  
    [10;5;5]            [15]     [20] leave 15
    [5;5]               [15]     [20 ; 10] take 10 
    [5]                 [15]     [5 ; 20 ; 10] take 5
                  have 25 and i win 

*)

let brute (avail : int list) (target : int) : int list list = 
    let mutable solutions : int list list = []
    let mutable solCount : int = 0
    let rec foo (avail2 : int list) (chosen : int list) (tot : int) : unit  = 
       // printfn $"avail2 = {avail2} : chosen = {chosen} : tot = {tot}" 
       if tot = target then solutions <- chosen :: solutions 
                            solCount <- solCount + 1 
                            (printfn "solution {%A} : %A" solCount chosen)
                            ()
       elif tot > target then () 
       else match avail2 with 
            | [] -> ()
            | hd :: tl  ->  foo tl (hd :: chosen) (tot + hd)  
                            foo tl chosen tot 
    foo avail [] 0 
    List.rev solutions



let ex2sol = brute ex2 25                                                             

let in2sol = brute in2 150     

let part1 = in2sol.Length 

(*
i get multiple answers , why should this be since i either take from list or ignore item from list 
re-jig move tot > target out of the match construct , we were able to get back to 

#time 

turn timing on / off 

*)
        

let brute2 (avail : int list) (target : int) : int list list = 
    let mutable solutions : int list list = []
    let mutable solCount : int = 0
    let mutable solSize : int = System.Int32.MaxValue
    let record (chosen : int list) : unit  = 
        let len = chosen.Length 
        if len < solSize then solSize <- len 
                              solutions <- [chosen]
        elif len = solSize then solutions <- chosen :: solutions
        else ()
    let rec foo (avail2 : int list) (chosen : int list) (tot : int) : unit  = 
       // printfn $"avail2 = {avail2} : chosen = {chosen} : tot = {tot}" 
       if tot = target then record chosen
       elif tot > target then () 
       else match avail2 with 
            | [] -> ()
            | hd :: tl  ->  foo tl (hd :: chosen) (tot + hd)  
                            foo tl chosen tot 
    foo avail [] 0 
    List.rev solutions


let in2sol2 = brute2 in2 150     

let part2 = in2sol2.Length

printfn $"part1 = {part1}"
printfn $"part2 = {part2}"






