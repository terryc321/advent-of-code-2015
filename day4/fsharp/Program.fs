
open System
open System.Security.Cryptography
open System.Text

let md5Hex (input: string) : string =
    let bytes = Encoding.UTF8.GetBytes(input)
    let hashBytes = MD5.HashData(bytes) // byte[] (16 bytes)
    Convert.ToHexString(hashBytes).ToLowerInvariant()

let digest = md5Hex "abcdef" // "e80b5017098950fc58aad83c8c14978e"

let abc = "abcdef"
let digestI (i : int) : string = md5Hex $"{abc}{i}"

let firstFour (s:string) : string = s.Substring(0,4)
let firstFive (s:string) : string = s.Substring(0,5)
let firstSix (s:string) : string = s.Substring(0,6)

let c5 = firstFive abc
let c6 = firstSix abc

let brute (secret : string) : int =    
    let rec iter i =
        let md = md5Hex $"{secret}{i}"
        if firstFive md = "00000" then i
            else iter (i + 1)
    iter 1
        
let check1 = brute "abcdef"
let check2 = brute "pqrstuv"

let part1 = brute "bgvyzdsv"

let brute2 (secret : string) : int =    
    let rec iter i =
        let md = md5Hex $"{secret}{i}"
        if firstSix md = "000000" then i
            else iter (i + 1)
    iter 1
        
let part2 = brute2 "bgvyzdsv"    

(*
> part1;;
val it: int = 254575

> part2;;
val it: int = 1038736

> check1;;
val it: int = 609043

> check2;;
val it: int = 1048970

 *)
