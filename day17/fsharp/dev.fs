
//let inputPath = Path.Combine(__SOURCE_DIRECTORY__, "..", "input.txt")

//let examplePath = Path.Combine(__SOURCE_DIRECTORY__, "..", "example.txt")

(*
[|"Comet"; "can"; "fly"; "14"; "km/s"; "for"; "10"; "seconds,"; "but"; 
    0         1     2     3      4       5     6       7           8   

   "then"; "must"; "rest"; "for"; "127"; "seconds."|];
     9      10      11      12     13       14 

*)  

(*
let read2 (path : string) = 
  let sits = File.ReadLines(path)
             |> Seq.map (fun (x : string) -> x.Split(' ') )              
             |> Seq.map (fun (x : string array) -> (x[0], int x[3] , int x[6] , int x[13]))
  Seq.toArray sits
 
let ex2 = read2 examplePath

let in2 = read2 inputPath
// printf $" in = %A"  in2 

*)


