
(*

aoc2015day5



A nice string is one with all of the following properties:

It contains at least one letter that appears twice in a row, like xx, abcdde (dd), or aabbccdd (aa, bb, cc, or dd).
It does not contain the strings ab, cd, pq, or xy, even if they are part of one of the other requirements.

*)

//open System
open System.IO
//open System.Text


let text = File.ReadAllLines("../input.txt")


// It contains at least three vowels (aeiou only), like aei, xazegov, or aeiouaeiouaeiou.
let threeVowels (s : string) : bool =
    let len : int = s.Length  
    let rec iter i c =
        if c >= 3 then true
        elif i < len then let ch = s[i]
                          match ch with
                                | 'a' | 'e' | 'i' | 'o' | 'u' -> iter (i + 1) (c + 1)
                                | _ -> iter (i + 1) c
        else false
    iter 0 0

let c1 = threeVowels "aei"
let c2 = threeVowels "xxx"

// It contains at least one letter that appears twice in a row, like xx, abcdde (dd), or aabbccdd (aa, bb, cc, or dd).
let twiceRow (s : string) : bool =
    let len : int = s.Length  
    let rec iter i =
        let j = i + 1
        if j < len then let ch = s[i]
                        let ch2 = s[j]
                        if ch = ch2 then true else iter (i + 1)
        else false
    iter 0


let c3 = twiceRow "aa"
let c4 = twiceRow "abc"

// It does not contain the strings ab, cd, pq, or xy, even if they are part of one of the other requirements.
let badContain (s : string) : bool =
    let len : int = s.Length  
    let rec iter i =
        let j = i + 1
        if j < len then let ch = s[i]
                        let ch2 = s[j]
                        match (ch , ch2 ) with 
                        | ('a','b') | ('c','d') | ('p','q') | ('x','y') -> true
                        | _ -> iter (i + 1)
        else false
    iter 0

let c5 = badContain "aecdfg"

let nice (s:string) : bool = 
    let c1 = threeVowels s
    let c2 = twiceRow s 
    let c3 = badContain s
    c1 && c2 && (not c3)


let checks = [ nice("ugknbfddgicrmopn") ; nice("aaa") ;  nice("jchzalrnumimnmhp") ; nice("haegwjzuvuyypxyu") ; nice("dvszwmarrgswjxmb") ]

(*
ugknbfddgicrmopn is nice because it has at least three vowels (u...i...o...), a double letter (...dd...), and none of the disallowed substrings.
aaa is nice because it has at least three vowels and a double letter, even though the letters used by different rules overlap.
jchzalrnumimnmhp is naughty because it has no double letter.
haegwjzuvuyypxyu is naughty because it contains the string xy.
dvszwmarrgswjxmb is naughty because it contains only one vowel.
*)

// how many strings are nice
let niceList = Array.filter nice text 
let niceLength = niceList.Length 
let part1 = niceLength 

// part two 

(*
a recursive version with indexes is just as bad 
given a string - make all pairs 

abcdefg
(a,b) ?? (c,d)(d,e)  ??

// does a string contain a pair of characters [A][B]....[A][B] .... 
let containsPair2 (s : string) (c1 : char) (c2: char) (k : int): bool =
    let len : int = s.Length  
    let rec iter i =
        let j = i + 1
        if j <= (len - 1) then let ch = s[i]
                               let ch2 = s[j]
                               //printfn $"checking k:{k} : i:{i}{ch} j:{j}{ch2} of len:{len}\n"
                               if ch = c1 && ch2 = c2 then true
                               else iter (i + 1)
        else false
    iter k

let containsPair3 (s:string) : bool = 
    let len : int = s.Length  
    let qk i = containsPair2 (s.Substring(2)) s[i] s[i+1] (i+2)
    let rec iter i =
        let j = i + 1
        let k = i + 2 
        if k < len then 
            match qk k with 
            | false -> iter (i + 1)
            | true -> true 
        else false
    iter 0
*)

let containsPair (s:string) =
    let len : int = s.Length  
    let mutable out = false
    for i = 0 to (len - 4) do
      let ch = s[i]
      let ch2 = s[i+1]
      for j = (i+2) to (len-2) do 
        let ch3 = s[j]
        let ch4 = s[j+1]
        let same = ((ch = ch3) && (ch2 = ch4))
        if same then out <- true 
        //printf $"checking T: ({i}:{ch},{i+1}:{ch2}) vs ({j}:{ch3},{j+1}:{ch4}) of {len} => ?{same}\n"
    out 

let cp1 = containsPair "abacadaeafab"


(*
let debugContainsPair() = 
    for s in text do
        let m1 = containsPair s
        let m3 = containsPair3 s
        //printfn $"checking {s} for pairs\n"
        if m1 = m3 then () else printfn $"mis-match on {s} : containsPair {m1} : containsPair3 {m3}\n"

let out2 = debugContainsPair()
*)

// containsPair "qjhvhtzxzqqjkmpb"

// "abcdef".Substring(2)  // "cdef"





let middly (s:string) =
    let len : int = s.Length  
    let mutable out = false
    for i = 0 to (len - 3) do
      let ch = s[i]
      let ch2 = s[i+1]
      let ch3 = s[i+2]      
      let same = (ch = ch3)
      if same then out <- true 
      //printf $"checking T: ({i}:{ch},{i+1}:{ch2},{i+2}:{ch3}) of {len} => ?{same}\n"
    out 

//middly "aba"


// does this middly have a fault ?? 
let middly3 (s : string) : bool =
    let len : int = s.Length  
    let rec iter i =
        let j = i + 1
        let k = i + 2
        if k <= (len - 1) then  let c1 = s[i]
                                let c2 = s[j]
                                let c3 = s[k]
                                if (c1 = c3) then true 
                                else iter (i + 1)
        else false
    iter 0


let debugMiddly() = 
    for s in text do
        let m1 = middly s
        let m3 = middly3 s
        printfn $"checking {s}\n"
        if m1 = m3 then () else printf("mis-match on {s} : middly says {m1} : middly3 says {m3}\n")

let out = debugMiddly()


let nice2 (s:string) : bool = 
    let c1 = middly s
    let c2 = containsPair s 
    c1 && c2


let niceList2 = Array.filter nice2 text 
let niceLength2 = niceList2.Length 
let part2 = niceLength2 


(*
sometimes just give up on a bad implementation 


// suspect bug in containsPair3 
let nice3 (s:string) : bool = 
    let c1 = middly3 s
    let c2 = containsPair s 
    c1 && c2


let niceList3 = Array.filter nice3 text 
let niceLength3 = niceList3.Length 
let part2b = niceLength3 
*)


(*
val part1: int = 238
val part2: int = 69 
*)


(*
qjhvhtzxzqqjkmpb is nice because is has a pair that appears twice (qj) and a letter that repeats with exactly one letter between them (zxz).
xxyxx is nice because it has a pair that appears twice and a letter that repeats with one between, even though the letters used by each rule overlap.
uurcxstgmygtbstg is naughty because it has a pair (tg) but no repeat with a single letter between them.
ieodomkazucvgmuy is naughty because it has a repeating letter with one between (odo), but no pair that appears twice.

nice2 "qjhvhtzxzqqjkmpb"
nice2 "xxyxx"
nice2 "uurcxstgmygtbstg"
nice2 "ieodomkazucvgmuy"
*)          


