
open System.IO
open System.Text


let inputPath = Path.Combine(__SOURCE_DIRECTORY__, "..", "input.txt")

let text = File.ReadLines(inputPath)

(* 

lf AND lq -> ls
iu RSHIFT 1 -> jn
bo OR bu -> bv
NOT kt -> ku
kh LSHIFT 1 -> lb

*)

type Operand =
    | Wire of string
    | Signal of uint16

type Expr =
    | Assign of Operand
    | Not of Operand
    | And of Operand * Operand
    | Or of Operand * Operand
    | LShift of Operand * int
    | RShift of Operand * int

type Instruction = {
    Expr: Expr
    Target: string
}

let parseOperand (s: string) : Operand =
    match System.UInt16.TryParse(s) with
    | true, value -> Signal value
    | false, _ -> Wire s

let parseInstruction (line: string) : Instruction =
    let parts = line.Split([| " -> " |], System.StringSplitOptions.TrimEntries)
    let lhs, target = parts[0], parts[1]
    let tokens = lhs.Split(' ', System.StringSplitOptions.RemoveEmptyEntries)

    let expr =
        match tokens with
        | [| value |] -> Assign (parseOperand value)
        | [| "NOT"; operand |] -> Not (parseOperand operand)
        | [| left; "AND"; right |] -> And (parseOperand left, parseOperand right)
        | [| left; "OR"; right |] -> Or (parseOperand left, parseOperand right)
        | [| left; "LSHIFT"; shift |] -> LShift (parseOperand left, int shift)
        | [| left; "RSHIFT"; shift |] -> RShift (parseOperand left, int shift)
        | _ -> failwithf "Unrecognized instruction: %s" line

    { Expr = expr; Target = target }

let parsedList = text |> Seq.map parseInstruction |> Seq.toList

//parseInstruction "lx -> a"
//Seq.take 20 instructions

open System.Collections.Generic

let memo = Dictionary<string, uint16>()
let instructions = Map.ofList [ for inst in parsedList -> inst.Target, inst.Expr ]

let rec evalOperand (op: Operand) : uint16 =
    match op with
    | Signal v -> v
    | Wire name -> evalWire name

and evalWire (name: string) : uint16 =
    match memo.TryGetValue(name) with
    | true, cached -> cached
    | false, _ ->
        let result =
            match instructions[name] with
            | Assign op -> evalOperand op
            | Not op -> ~~~(evalOperand op)
            | And (a, b) -> (evalOperand a) &&& (evalOperand b)
            | Or (a, b) -> (evalOperand a) ||| (evalOperand b)
            | LShift (a, n) -> (evalOperand a) <<< n
            | RShift (a, n) -> (evalOperand a) >>> n
        memo[name] <- result
        result


let part1 = evalWire "a"

// clear memo 
memo.Clear ()

let part2 = do
    memo["b"] <- part1 
    let out = evalWire "a"
    printfn $" part2 evaluates to {out}\n"



(*

Bitwise NOT ~~~
Bitwise AND &&&
Bitwise OR  |||
Bitwise XOR ^^^
Left Shift  <<<
Right Shift >>>


> dotnet publish -c Release -r linux-x64

  Determining projects to restore...
  Restored /home/terry/code/advent-of-code-2015/day7/fsharp/fsharp.fsproj (in 12.38 sec).
  fsharp -> /home/terry/code/advent-of-code-2015/day7/fsharp/bin/Release/net10.0/linux-x64/fsharp.dll
  Generating native code
/home/terry/.nuget/packages/fsharp.core/10.0.114/lib/netstandard2.1/FSharp.Core.dll : warning IL3053: Assembly 'FSharp.Core' produced AOT analysis warnings. [/home/terry/code/advent-of-code-2015/day7/fsharp/fsharp.fsproj]
/home/terry/.nuget/packages/fsharp.core/10.0.114/lib/netstandard2.1/FSharp.Core.dll : warning IL2104: Assembly 'FSharp.Core' produced trim warnings. For more information see https://aka.ms/il2104 [/home/terry/code/advent-of-code-2015/day7/fsharp/fsharp.fsproj]
  fsharp -> /home/terry/code/advent-of-code-2015/day7/fsharp/bin/Release/net10.0/linux-x64/publish/

> time ./bin/Release/net10.0/linux-x64/publish/fsharp
 part2 evaluates to 2797

real	0m0.009s
user	0m0.002s
sys	0m0.007s

? i this actually doing anything , it seems rather fast for just this ?


*)




