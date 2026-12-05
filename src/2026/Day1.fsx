#load "./Util.fsx"
open FParsec
open Util

let sampleFile = "../../data/2026/sample/Day1.txt"
let acutalFile = "../../data/2026/actual/Day1.txt"

let parser : Parser<_,unit> = many (pint32 .>> spaces)

let incrementOrInsert dict key = Map.change key (function Some prev -> Some (prev + 1) | None -> Some 0) dict

let buildCounts ids =
  Seq.fold
    (fun dict id -> Map.change id (function Some prev -> Some (prev + 1) | None -> Some 0) dict)
    Map.empty
    ids

module Part1 =

  let run =
    System.IO.File.ReadAllText
    >> parse parser
    >> buildCounts
    >> Map.toSeq
    >> Seq.sortByDescending snd
    >> Seq.take 3
    >> Seq.map fst
    >> Seq.fold (*) 1

module Part2 =

  let run =
    System.IO.File.ReadAllText
    >> parse parser
    >> buildCounts
    >> Map.toSeq
    >> Seq.sortBy snd
    >> Seq.take 3
    >> Seq.map fst
    >> Seq.fold (*) 1

Part1.run sampleFile |> printfn "Part 1 Sample: %A"
Part1.run acutalFile |> printfn "Part 1 Actual: %A"

Part2.run sampleFile |> printfn "Part 2 Sample: %A"
Part2.run acutalFile |> printfn "Part 2 Actual: %A"
