
open System.IO
open System.Text

let text = File.ReadAllText("./input")

// For more information see https://aka.ms/fsharp-console-apps
printfn "Hello from F#"

// santas ( ) 
printfn $"{text}"

let mutable level = 0

for ch in text do
    match ch with
    | '(' -> level <- level + 1 
    | ')' -> level <- level - 1
    | other -> ()

printfn $"level was ${level}\n"

// part 2  

exception BasementReachedException of position: int

let mutable position = 0

// we have spurious characters in the input besides just open or close parens !
// so we have a separate position increment
try 
    position <- 0
    level <- 0
    for ch in text do
        
        match ch with
        | '(' -> begin 
                    position <- position + 1 
                    level <- level + 1                 
                    
                end
        | ')' -> begin 
                    position <- position + 1 
                    level <- level - 1 
                    if level < 0 then raise (BasementReachedException (position))                
                end
        | other -> ()
with 
| BasementReachedException pos -> 
    printfn $"exited early at position {position}"
| ex -> 
    printfn $"exception {exn} occurred"




