


open System.IO
open System.Text
 
let inputPath = Path.Combine(__SOURCE_DIRECTORY__, "..", "input.txt")
let examplePath = Path.Combine(__SOURCE_DIRECTORY__, "..", "example.txt")
let meInputPath = Path.Combine(__SOURCE_DIRECTORY__, "..", "me.txt")


let spaceSplit (x : string) : string seq = x.Split(' ')
let v = spaceSplit "a b c d e f"

(*
let readIn (path : string) = 
  let (ls : string seq ) = File.ReadLines(path)
  Seq.map (fun (x : string) -> x.Split(' ') ) ls

let ex = readIn examplePath
*)

// chomp - "Carol."   drop final character from string 
// chomp "david" => "davi"
let chomp (s : string) : string= s[.. s.Length - 2]


//  [|"David"; "would"; "gain"; "41"; "happiness"; "units"; "by"; "sitting"; "next"; "to"; "Carol."|]|]
//       0        1       2       3     4             5      6         7         8    9     10 

let read2 (path : string) = 
  let sits = File.ReadLines(path)
             |> Seq.map (fun (x : string) -> x.Split(' ') ) 
             |> Seq.toArray
  let res = Array.create (sits.Length) ("","",0)
  for i = 0 to (sits.Length - 1) do 
      let sit = sits[i]
      let (p1 : string) = sit[0]
      let (p2 : string) = chomp (sit[10])
      let (cv : int) = int (sit[3])
      let (v : int) = if sit[2] = "lose" then 0 - cv else cv
      res[i] <- (p1 , p2 , v)
  res 

let in2 = read2 inputPath
let ex2 = read2 examplePath
let me2 = read2 meInputPath


let findAllPeople edges =
    let mutable people = [] 
    let addPerson c = if List.contains c people then () else people <- (c :: people) 
    let add2People x = 
      match x with 
      | (c1,c2,_) -> (addPerson c1 ; addPerson c2)
    Array.iter add2People edges
    Set.ofList people

let pin2 = findAllPeople in2 
let pex2 = findAllPeople ex2 

let populateHappiness edges =
    let mutable dict = Map.ofList []
    for edge in edges do 
        match edge with 
        | (c1 , c2 , dis) -> dict <- Map.add (c1,c2) dis dict
    dict 

let din2 = populateHappiness in2 
let dex2 = populateHappiness ex2 

(*

for pt in path do 
               print $"{pt} "
            printfn "" 
             
// fp : first person chosen 
*)


let findSeating (edges : (string * string * int) array) =
    let people : Set<string> = findAllPeople edges
    let happyDict : Map<(string * string),int> = populateHappiness edges
    let mutable bestDist = 0
    let mutable bestPaths = []
    let costFn (x : string) (y : string) : int = Map.find (x,y) happyDict
    let seatingCost (x : string list) : int =
        let mutable cost = 0
        let (arr : string array) = List.toArray x 
        let len = arr.Length
        let lim = len - 1 
        for i = 0 to lim do        
            let left : int = if i = 0 then lim else i - 1 
            let right : int = if i = lim then 0 else i + 1 
            let cost1 : int = costFn arr[i] arr[left] ;
            let cost2 : int = costFn arr[i] arr[right] ;
            cost <- cost + cost1 + cost2
        //printfn $" total cost {cost} : {x} \n"
        cost    
    let rec brute people path = 
        if Set.isEmpty people then  // no more people to choose from
           let cost = seatingCost path
           if cost > bestDist then (bestDist <- cost ; bestPaths <- [path])
           elif cost = bestDist then bestPaths <- (path :: bestPaths)
           ()
        else for person in people do // pick
             let nextPeople = Set.remove person people 
             let nextPath = person :: path 
             brute nextPeople nextPath 
    brute people []
    (bestPaths , bestDist)



let fx2 = findSeating ex2 

let showSeating (xs : string list ) (cost : int) = 
    printf $"seating with cost {cost} :"
    for x in xs do 
      printf $"{x} "
    printfn ""


let part1 = 
     match findSeating in2 with 
     | ( hd :: _ , cost) -> showSeating hd cost

let part2 = match findSeating me2 with 
            | ( hd :: _ , cost) -> showSeating hd cost




(*

*) 

