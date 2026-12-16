
open System.IO
open System.Text

let inputPath = Path.Combine(__SOURCE_DIRECTORY__, "..", "input.txt")

// "" is 2 characters of code (the two double quotes), but the string contains zero characters.
// "abc" is 5 characters of code, but 3 characters in the string data.
// "aaa\"aaa" is 10 characters of code, but the string itself contains six "a" characters and a single, escaped quote character, for a total of 7 characters in the string data.
// "\x27" is 6 characters of code, but the string itself contains just one - an apostrophe ('), escaped using hexadecimal notation.

let text = File.ReadLines(inputPath) |> Seq.toArray
//let text : string array = [| "\"\"" ; "\"abc\"" ; "\"aaa\\\"aaa\"" ; "\"\\x27\""|]


// this is a comment

let _ = printfn $"hi there"


// The only escape sequences used are \\ (which represents a single backslash), \" (which represents a lone double-quote character), and \x plus two hexadecimal characters (which represents a single character with that ASCII code).
//  \\      x     1     2  
// [i]           
// [l-4] [l-3] [l-2] [l-1]      [len]

// \\       \\
// [l-2]  [l-1] [len]

// \\       " 
// [l-2]  [l-1]  [len] 

let countEncoded (s:string) : int = 
    let mutable i : int = 0 // index into string s
    let mutable c : int = 0 // count
    let len = s.Length // overall length of string s
    while i < len do 
        if (i <= (len - 4) && s[i] = '\\' && s[i+1] = 'x') then 
            c <- c + 1  // 
            i <- i + 4 
        elif (i <= (len - 2) && s[i] = '\\' && s[i+1] = '\\') then 
            c <- c + 1
            i <- i + 2
        elif (i <= (len - 2) && s[i] = '\\' && s[i+1] = '"') then 
            c <- c + 1
            i <- i + 2
        else // normal character
            c <- c + 1 
            i <- i + 1 
    c

let fish () = 
    let mutable totC = 0
    let mutable totE = 0
    for s in text do 
        totC <- totC + s.Length 
        totE <- totE + (countEncoded s) - 2
        printf $" {s} : count({totC})  encoded({totE})\n"
    totC - totE 

let part1 = fish ()

//  totals : count(6310)  encoded(5577)
//  we get a difference of 733  ???what???

        

