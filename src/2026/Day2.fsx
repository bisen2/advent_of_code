#load "./Util.fsx"
open FParsec
open Util

let sampleFile1 = "../../data/2026/sample/Day2_1.txt"
let sampleFile2 = "../../data/2026/sample/Day2_2.txt"
let sampleFile3 = "../../data/2026/sample/Day2_3.txt"
let actualFile = "../../data/2026/actual/Day2.txt"

let instructionParser : Parser<_,unit> =
  (pchar 'r' >>% 0u)
  <|>
  (pchar 'o' >>% 1u)
  <|>
  (pchar 'y' >>% 2u)
  <|>
  (pchar 'g' >>% 3u)
  <|>
  (pchar 'b' >>% 4u)
  <|>
  (pchar 'v' >>% 5u)

let translateInstr x =
  match x with
  | 0u -> "r"
  | 1u -> "o"
  | 2u -> "y"
  | 3u -> "g"
  | 4u -> "b"
  | 5u -> "v"
  | _ -> failwith "Unexpected"

let programParser = many instructionParser

let distTo start moveTo =
  if moveTo > start then
    moveTo - start
  else
    6u - (start - moveTo)

let programDist =
  Seq.fold
    (fun (pos, totDist) moveTo -> (moveTo, totDist + distTo pos moveTo))
    (0u, 0u)
  >> snd

module Part1 =

  let runStr =
    parse programParser
    >> programDist

  let run =
    System.IO.File.ReadAllText
    >> runStr

module Part2 =

  let rec chooseNextWaypoint pos available =
    match Seq.tryFindIndex ((=) pos) available with
    | Some idx -> (pos, idx)
    | None when pos = 0u -> chooseNextWaypoint 6u available
    | _ -> chooseNextWaypoint (pos - 1u) available

  let sortProgram instructions =
    let rec sortImpl pos unsorted sorted =
      // printfn "Pos: %A, Unsorted: %A, Sorted: %A" pos (translate unsorted) (translate sorted)
      match unsorted with
      | [] -> sorted
      | _ ->
              let next, idx = chooseNextWaypoint pos unsorted
              sortImpl next (List.removeAt idx unsorted) (next :: sorted)
    let test =
      List.tryFindIndex ((=) 0u)
    match instructions with
    | [] -> []
    // Grab the first 0 ('r') and use that as our starting point
    | xs -> sortImpl 0u (List.removeAt (List.findIndex ((=) 0u) xs) xs) [0u]
    |> List.rev

  let runStr =
    parse programParser
    >> sortProgram
    >> programDist

  let run =
    System.IO.File.ReadAllText
    >> runStr

Part1.runStr "roygbv" |> printfn "Part 1 Sample 1: %A"
Part1.runStr "vbgyor" |> printfn "Part 1 Sample 2: %A"
Part1.runStr "vvvvvv" |> printfn "Part 1 Sample 3: %A"
Part1.run actualFile |> printfn "Part 1 Actual: %A"

"vrvbvg" |> Part2.runStr |> printfn "Part 2 Sample 1: %A"
"groovyyoyo" |> Part2.runStr |> printfn "Part 2 Sample 2: %A"
"roygbvroygbvroygbv" |> Part2.runStr |> printfn "Part 2 Sample 3: %A"
Part2.run actualFile |> printfn "Part 2 Actual: %A"
