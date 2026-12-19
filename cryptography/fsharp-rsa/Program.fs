
// # added .fsproj
// <OptimizationPreference>Speed</OptimizationPreference> 
//
// # compile with 
// > dotnet publish -c Release -r linux-x64
//
//  <PackageReference Include="Open.Numeric.Primes" Version="4.0.4" />

// #r dotnet add package Open.Numeric.Primes
// dotnet add package Open.Numeric.Primes 
// dotnet add package Open.Numeric.Primes --version 4.0.4
//#r "nuget: Open.Numeric.Primes, 4.0.4"

// dotnet package search Open.Numeric.Primes
#if INTERACTIVE
#r "nuget: Open.Numeric.Primes, 4.0.4"
#endif

open Open.Numeric.Primes
open System.Numerics

//expect false
let rsa100 = bigint.Parse "1522605027922533360535618378132637429718068114961380688657908494580122963258952897654000350692006139" 
// attempt to factorise this large number

let isPrime (n: BigInteger) =
    let mutable value = n
    Number.IsPrime(&value)

let factors (n : bigint) =
    printfn $"factorising {n} : check its not prime ? {isPrime n}\n"
    let rec find (n : bigint) (divisor : bigint) =
        if n <= 1I then
            []
        elif n % divisor = 0I then
            printfn $" found divisor {divisor} \n"
            divisor :: find (n / divisor) divisor
        elif divisor * divisor > n then
            [ n ]
        else
            find n (divisor + 1I)
    find n 2I

let challenge1 () = factors ( rsa100 )

let _ = challenge1 () |> ignore 

(* utterly hopeless job since *)

(*
// 53 and 61 
// ---------------------------------------------------

let rec extendedGcd (a : bigint) (b : bigint) : bigint * bigint * bigint =
    if b = 0I then
        (a, 1I, 0I)
    else
        let (g, x1, y1) = extendedGcd b (a % b)
        let x = y1
        let y = x1 - (a / b) * y1
        (g, x, y)


let (g, x, y) = extendedGcd 3120I 17I

// how do i print a bigint?
printfn $"gcd = {g}"
printfn $"x = {x}"
printfn $"y = {y}"

let modInverse (e : bigint) (m : bigint) =
    let (g, _, x) = extendedGcd m e
    if g <> 1I then
        failwith "Modular inverse does not exist"
    else
        ((x % m) + m) % m

let d : bigint = modInverse 17I 3120I

printfn $"Private exponent d = {d}" 

// little inline unit test
let expect condition =
    if not condition then
        failwith "Expectation failed"

expect ((17I * d) % 3120I = 1I)

let modPow (b : bigint) (e : bigint) (m : bigint) =
    let mutable result = 1I
    let mutable baseValue = b % m
    let mutable exponent = e

    while exponent > 0I do
        if exponent % 2I = 1I then
            result <- (result * baseValue) % m

        baseValue <- (baseValue * baseValue) % m
        exponent <- exponent / 2I

    result

(*
let primeFactors (n : bigint) =
    let rec find (n : bigint) (divisor : bigint) =
        if n <= 1I then
            []
        elif n % divisor = 0I then
            divisor :: find (n / divisor) divisor
        elif divisor * divisor > n then
            [ n ]
        else
            find n (divisor + 1I)

    find n 2I


(* presumably n is a product of two large primes *)


primeFactors (bigint.Parse "91")
// [7; 13]

primeFactors (bigint.Parse "360")
// [2; 2; 2; 3; 3; 5]

// just two factors 
let findTwoFactors (n : bigint) : (bigint * bigint) option =
    let rec find (d : bigint) =
        if d * d > n then None
        elif n % d = 0I then
            Some (d, n / d)
        else
            find (d + 1I)
    find 2I



//Number.IsPrime(104729)
let mutable n = BigInteger(104729)
Number.IsPrime(&n)



isPrime (BigInteger(104723))

isPrime (104723848923894892389489234892893482384898923489892348928934892348992348923I)

*)
*) // nested comments 


