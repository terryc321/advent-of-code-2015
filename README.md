# Advent of code 2015

## visual

working on a premature experiment with fsharp and raylib to see if
we can get a viewer working at same time as solving the problem

### async 

we need to get some experience using asynchronous programming in fsharp

```fsharp

open System.IO
open System.Threading.Tasks
File.WriteAllText("foo.txt", "Hello, world") ❶
let text : string = File.ReadAllText "foo.txt" ❷
let textAsync : Task<string> = File.ReadAllTextAsync "foo.txt"
```


## Haskell programs

done day 1 .. 8 inclusive , jumped ahead to day 19 ...

frazzled head ... 

** Haskell libraries 
using cabal able to use MD5 implementation , first major breakthrough using haskell
as of yet , still just using haskell like "poking the bear" 

## Coupling

solutions in multiple languages

at moment haskell simply doing map f xs , with adder possibly
nothing more complicated

how coupled do want haskell code to be regards complete build system ?
can we do everything from scratch on each problem ?
using no inherit capabilities ?

lets get the solutions in haskell code first round
then figure out if we can improve the solutions , perhaps

## Guile , Chicken scheme

both require their own flavour of scheme 
is it possible to build a common infra-structure like slib 
whatever happened to slib anyway ?

## 
