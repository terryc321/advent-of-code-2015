


open System.IO
open System.Text
 
let inputPath = Path.Combine(__SOURCE_DIRECTORY__, "..", "input.txt")

let examplePath = Path.Combine(__SOURCE_DIRECTORY__, "..", "example.txt")

(*
[|"Comet"; "can"; "fly"; "14"; "km/s"; "for"; "10"; "seconds,"; "but"; 
    0         1     2     3      4       5     6       7           8   

   "then"; "must"; "rest"; "for"; "127"; "seconds."|];
     9      10      11      12     13       14 

*)  


let read2 (path : string) = 
  let sits = File.ReadLines(path)
             |> Seq.map (fun (x : string) -> x.Split(' ') )              
             |> Seq.map (fun (x : string array) -> (x[0], int x[3] , int x[6] , int x[13]))
  Seq.toArray sits
 
let ex2 = read2 examplePath

let in2 = read2 inputPath

// type Cmd = Ask | Tick 

(* 
given ("Comet", 14, 10, 127) can we simulate it 

state = 0 then running 

*)

let sim (name : string) (speed : int) (count : int) (delay : int) (limit : int) =     
    let mutable dist2 = 0   
    let mutable count2 = count
    let mutable delay2 = delay
    let mutable state = 0 
    for t = 1 to limit do 
        if state = 0 then 
            if count2 = 0 then (state <- 1 ; count2 <- count ; delay2 <- delay)
            else (count2 <- count2 - 1 ; 
                  dist2 <- dist2 + speed ; 
                  // printfn $"ran a dist of {speed} : now at {dist2}"
                  ()
            )
        else 
            if delay2 = 0 then (state <- 0 ; count2 <- count ; delay2 <- delay) 
            else (delay2 <- delay2 - 1 ; 
                  // printfn "waiting"
                  ()
            )
    dist2

let c1 = sim "comet" 14 10 127 1
let c10 = sim "comet" 14 10 127 10
let c11 = sim "comet" 14 10 127 11
let c12 = sim "comet" 14 10 127 12
let c1000 = sim "comet" 14 10 127 1000

let simIn2 limit = 
   let mutable r = []
   for c in in2 do 
       match c with 
       | (name , speed , count , delay) -> (let dist = sim name speed count delay limit ;
                                           r <- (name,dist) :: r)
   r

let part1bad = simIn2 2503
(*
we get wrong answers ... clearly the simulation didnt work 

val part1bad: (string * int) list =
  [("Prancer", 2550); ("Dancer", 2208); ("Dasher", 2478); ("Cupid", 2550);
   ("Comet", 2548); ("Blitzen", 2565); ("Donner", 2565); ("Rudolph", 2520);
   ("Vixen", 2527)]

2503 time limit 
lets look at ("Vixen", 19, 7, 124)  speed=19 for=7 seconds then waits for 124 seconds 

start   
  0      7      ........ waits another 124 seconds  ->  131 
   dist elapsed = 19 * 7 
*)

(*

cant satisfy type checker or syntax parser to accept this version 

let sim2 name speed count delay limit = 
    let mutable t = 0 
    let mutable dist = 0 
    while t < limit do 
        if (t + count) > limit then while t < limit do 
                                      dist <- dist + speed 
                                      t <- t + 1 
        elsif (t + count + delay) > limit then dist <- dist + (speed * count) 
                                               t <- limit
        else   dist <- dist + speed * count 
               t <- t + count + delay 
               printf $"{name} has ran {dist} in time {t}\n" 
    dist 


here is another failed functional version 

let sim2 name speed count delay limit = 
   let rec foo t ct dist = 
       printfn $" foo {t} {ct} {dist} "
       if t = limit then dist 
       else if ct > 0 then ( let dist2 = dist + speed 
                             let t2 = t + 1 
                             let ct2 = ct - 1 
                             foo t2 ct2 dist2 ) 
            else foo2 (t + 1) (delay - 1) dist 
   and foo2 t ct dist =
       printfn $" foo2 {t} {ct} {dist} "
       if t = limit then dist 
       else if ct > 0 then ( let t2 = t + 1
                             let ct2 = ct - 1 
                             foo2 t2 ct2 dist )
            else foo (t + 1) (count - 1) (dist + speed)
   foo 0 (count - 1) 0

// huh - fsi completely ignoring print length ?
//fsi.PrintLength <- 1000

//let vdist lim = sim2 "vixen" 19 7 124 lim 
let vdist lim = sim2 "vixen" 10 1 1 lim 

let vmap = List.map (fun x -> vdist x ) [1 .. 10 ]

let v1 () = 
  let xs = [1 .. 2503] 
  let mp = List.map (fun x -> sim2 "vixen" 19 7 124 x) xs 
  printfn "%A" mp 
  ()
*)



(*
// some syntax problems 
let c = 3 
match c with 
 | c > 2 -> "yes" 
 | _ -> "no"     
*)        

type Deer = Run | Sleep

let stateP (d:Deer) = 
  match d with 
  | Run -> "run"
  | Sleep -> "sleep"

    
(* 
surprisingly difficult to get this correct 

*)

let sim3 (name : string) (speed : int) (count : int) (delay : int) (limit : int) = 
    let mutable dist : int = 0
    let mutable t : int = 0
    let mutable state : Deer = Run 
    let mutable run : int = count 
    let mutable sleep : int = delay 
    while t < limit do 
        //printfn $"state {stateP state} : time {t} : dist {dist} " 
        match state with 
        | Run -> if run < 2 then ( t <- t + 1 ;
                                  dist <- dist + speed ;
                                  run <-  count ;
                                  state <- Sleep )
                 else  ( 
                         t <- t + 1 ;
                         dist <- dist + speed ;
                         run <- run - 1 )
        | Sleep -> if sleep < 2 then ( 
                                      t <- t + 1  ;                         
                                      sleep <- delay ; 
                                      state <- Run )
                   else ( 
                          t <- t + 1 ;
                          sleep <- sleep - 1 )
    dist


let simIn3 limit = 
   let mutable r = []
   for c in in2 do 
       match c with 
       | (name , speed , count , delay) -> (let dist = sim3 name speed count delay limit ;
                                           r <- (name,dist) :: r)
   r

(*
let _ = simIn3 0 

let _ = simIn3 1 

let vdist lim = sim3 "vixen" 10 1 1 lim 

let vmap = List.map (fun x -> vdist x ) [1 .. 10 ]
*)

let part1 = let out = simIn3 2503 
            printf "part 1 : "
            for o in out do 
                printf $" {o} \n"



        
    
