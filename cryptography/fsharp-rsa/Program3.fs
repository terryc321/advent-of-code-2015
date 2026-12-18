
// some more cryptography stuff 
#r "nuget: Aprismatic.BigIntegerExt, 0.2.0.2"

open System.Numerics
open Aprismatic

let n = BigInteger(104729)
let rng = System.Security.Cryptography.RandomNumberGenerator.Create()

n.IsProbablePrime(8, rng)

