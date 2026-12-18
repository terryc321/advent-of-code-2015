
 // #r dotnet add package Open.Numeric.Primes
#r "nuget: Open.Numeric.Primes, 4.0.4"

open Open.Numeric.Primes
open System.Numerics

let isPrime (n: BigInteger) =
    let mutable value = n
    Number.IsPrime(&value)

let factors (n : bigint) =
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

let challenge1 = factors ( bigint.Parse "3233")
// 53 and 61 
// ---------------------------------------------------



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
