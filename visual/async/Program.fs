
(* 
introduction to asynchronous programming 

*)

open System.IO

open System.Threading.Tasks

File.WriteAllText("foo.txt", "Hello, world")

let text : string = File.ReadAllText "foo.txt"


File.WriteAllText("foo2.txt", "this is foo2 file contents ! ")

let textAsync : Task<string> = File.ReadAllTextAsync "foo2.txt"

let theText : string = textAsync.Result

(*
fsharp 


*)


let writeToFileAsync (fileName : string) (data : string) : Task<int> = task { 
 do! System.IO.File.AppendAllTextAsync(fileName , data)
 let! data = System.IO.File.ReadAllTextAsync fileName 
 return data.Length 
}

let len = "this is really inappropriate asynchronous behaviour".Length     

// its appending any who 
let v = writeToFileAsync "foo2.txt"  "this is really inappropriate asynchronous behaviour"

let i = v.Result

(* these result in a file not found exception 
create file1.txt file2.txt file3.txt
wrap asynchronous file reads inside a task block 
also let has become let !   let bang 
     do has become do !   do bang 
*)

let readTask = task {
 let! file1 = System.IO.File.ReadAllTextAsync "file1.txt"
 let! file2 = System.IO.File.ReadAllTextAsync "file2.txt"
 let! file3 = System.IO.File.ReadAllTextAsync "file3.txt"
 return $"{file1} {file2} {file3}"
}

let r = readTask.Result

let readTask2 = task {
    let! allFiles = [ "file1.txt"
                      "file2.txt"
                      "file3.txt" ] 
                      |> List.map File.ReadAllTextAsync 
                      |> Task.WhenAll 
    return allFiles
         |> Array.reduce (sprintf "%s %s") 
   }

//readTask2.Result

let writeToFileAsyncMix (fileName : string) (data : string ) : Task<int> =
 printfn "1. This is happening synchronously!" 
 Task.Delay(3000).Wait() 
 printfn "2. Kicking off the background work!"
 let result = task { 
    do! System.IO.File.AppendAllTextAsync(fileName, data)
    do! Task.Delay(3000) 
    printfn "4. This is happening asychronously!"
    let! data = System.IO.File.ReadAllTextAsync fileName
    return data.Length
 }
 printfn "3. Doing something more, now let's return the task" 
 result 

let v2 () = 
  writeToFileAsyncMix "foo2.txt"  "In this variant of writeToAsync, rather than starting the task block
                                   immediately, we only do it part way through the function. Code
                                   outside of the task block is executed immediately in the foreground.
                                   Unlike async/await, you can see exactly where background work
                                   starts and stops. If you run this code, you’ll see something like the
                                   following"
  printfn $" finished demo v2 "



