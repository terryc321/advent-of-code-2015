
open System.IO
open System.Text

let inputPath = Path.Combine(__SOURCE_DIRECTORY__, "..", "input.txt")

let examplePath = Path.Combine(__SOURCE_DIRECTORY__, "..", "example.txt")

// type of City 
type City = City of string

// let an edge join two cities
type Edge = City * City * int

//[|"London"; "to"; "Dublin"; "="; "464"|]
//     0       1      2        3     4
let normalize (x : string array) : Edge 
    = (City (x[0]) , City (x[2]) , int (x[4]))

let readFile path = 
 File.ReadLines(path)
  |> Seq.map (fun x -> x.Split(' '))
  |> Seq.map normalize
  |> Seq.toArray
  
let input : Edge array = readFile inputPath 

let example : Edge array = readFile examplePath

// shortest distance
// make a list of all the cities 
// c1 : City "London"  likewise c2 : City "Aberdeen"

let findAllCities (edges : Edge array) =
    let mutable cities = [] 
    let addCity c = if List.contains c cities then () else cities <- (c :: cities) 
    edges 
    |> Array.iter (fun x -> match x with 
                              | (c1 , c2 , _) -> addCity c1 ; addCity c2)        
    Set.ofList cities

// populate a distance map 
let populateDistances (edges : Edge array) : Map< City * City , int> = 
    let mutable dict = Map.ofList []
    for edge in edges do 
        match edge with 
        | (c1 , c2 , dis) -> (dict <- Map.add (c1,c2) dis dict ;
                             dict <- Map.add (c2,c1) dis dict)
    dict 

let ds = populateDistances input 
let dist = Map.find (City "Faerun", City "Arbre") ds 
let dist2 = Map.find (City "Arbre", City "Faerun") ds 

//findAllCities input 
//findAllCities example 

let v = findAllCities example 
        |> Set.remove (City "London")
        |> Set.remove (City "Belfast")
        |> Set.remove (City "Dublin")


// set distance to be some absurd large value if we reach when we have exhausted all cities with examplePath
// then declare a winner 


let findShortestDistance (edges : Edge array) =
    let cities = findAllCities edges
    let distanceDict = populateDistances edges
    let mutable bestDist = System.Int32.MaxValue
    let mutable bestPaths = []
    let rec brute cities current path dist = 
        if dist > bestDist then () // gone too far 
        else if Set.isEmpty cities then  // no more cities to choose from
                if dist > bestDist then  // redundant check ! can never be true ...
                   () // too far 
                else if dist = bestDist then 
                   // record path 
                   bestPaths <- path :: bestPaths
                else // found new best , clear house
                   bestDist <- dist 
                   bestPaths <- [ path ] 
        else for city in cities do // picked city 
             let nextDist : int = dist + (Map.find (current, city) distanceDict)
             let nextCities = Set.remove city cities 
             let nextPath = city :: path 
             let nextCurrent = city 
             brute nextCities nextCurrent nextPath nextDist
    // picked initial starting city 
    // initial distance 0 travelled since its the starting point 
    for city in cities do 
             let nextDist = 0
             let nextCities = Set.remove city cities 
             let nextPath = [city]
             let nextCurrent = city 
             brute nextCities nextCurrent nextPath nextDist
    // show best results 
    (bestPaths , bestDist)

let ex = findShortestDistance example 
let part1 = findShortestDistance input

// val ex: City list list * int =
//   ([[City "Belfast"; City "Dublin"; City "London"];
//     [City "London"; City "Dublin"; City "Belfast"]], 605)
// val part1: City list list * int =
//   ([[City "Norrath"; City "Faerun"; City "Straylight"; City "Tristram";
//      City "AlphaCentauri"; City "Snowdin"; City "Arbre"; City "Tambi"];
//     [City "Tambi"; City "Arbre"; City "Snowdin"; City "AlphaCentauri";
//      City "Tristram"; City "Straylight"; City "Faerun"; City "Norrath"]], 251)

  
let findLongestDistance (edges : Edge array) =
    let cities = findAllCities edges
    let distanceDict = populateDistances edges
    let mutable bestDist = 0
    let mutable bestPaths = []
    let rec brute cities current path dist = 
        
        if Set.isEmpty cities then  // no more cities to choose from
                if dist < bestDist then  
                   ()  // not far enough
                else if dist = bestDist then 
                   // record path 
                   bestPaths <- path :: bestPaths
                else // found new best , clear house
                   bestDist <- dist 
                   bestPaths <- [ path ] 
        else for city in cities do // picked city 
             let nextDist : int = dist + (Map.find (current, city) distanceDict)
             let nextCities = Set.remove city cities 
             let nextPath = city :: path 
             let nextCurrent = city 
             brute nextCities nextCurrent nextPath nextDist
    // picked initial starting city 
    // initial distance 0 travelled since its the starting point 
    for city in cities do 
             let nextDist = 0
             let nextCities = Set.remove city cities 
             let nextPath = [city]
             let nextCurrent = city 
             brute nextCities nextCurrent nextPath nextDist
    // show best results 
    (bestPaths , bestDist)


let ex2 = findLongestDistance example    
     
let part2 = findLongestDistance input         
    
// val ex2: City list list * int =
//   ([[City "Belfast"; City "London"; City "Dublin"];
//     [City "Dublin"; City "London"; City "Belfast"]], 982)
// 
// >      
// let part2 = findLongestDistance input         
// ;;
// val part2: City list list * int =
//   ([[City "Snowdin"; City "Tambi"; City "Norrath"; City "AlphaCentauri";
//      City "Straylight"; City "Arbre"; City "Faerun"; City "Tristram"];
//     [City "Tristram"; City "Faerun"; City "Arbre"; City "Straylight";
//      City "AlphaCentauri"; City "Norrath"; City "Tambi"; City "Snowdin"]], 898)
     












