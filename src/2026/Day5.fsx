#load "./Util.fsx"
open FParsec
open Util

let sampleFile = "../../data/2026/sample/Day5.txt"
let actualFile = "../../data/2026/actual/Day5.txt"

// These first three lines are all we need to change to update the underlying data types
type Digit = uint16
let toDigit = System.UInt16.Parse
let toInt = System.Int64.Parse

module Digit =
  let parse c = c.ToString() |> toDigit
  let toString = _.ToString()
  let toInt = toString >> toInt

module Value =
  let parse = Seq.map Digit.parse

  let toString value =
    value
    |> Seq.map Digit.toString
    |> String.concat ""

  let toInt value =
    value
    |> toString
    |> toInt

  let ofInt value =
    value.ToString()
    |> Seq.map (fun c -> c.ToString() |> Digit.parse)

type Operation =
  | Append of Digit
  | Multiply of Digit
  | Divide of Digit
  | Replace of Digit * Digit
  | Octal
  | Backspace

module Operation =

  let apply operation value =
    match operation with
    | Append digit -> Seq.append value [digit]
    | Multiply digit ->
        Value.toInt value * Digit.toInt digit
        |> Value.ofInt
    | Divide digit ->
        Value.toInt value / Digit.toInt digit
        |> Value.ofInt
    | Replace (find, replace) -> Seq.map (fun x -> if x = find then replace else x) value
    | Octal -> System.Convert.ToString(Value.toInt value, 8) |> Value.parse
    | Backspace ->
        if Seq.length value < 2 then
          [0us]
        else
          Seq.rev value |> Seq.tail |> Seq.rev

  let rec applyMany operations value =
    match operations with
    | [] -> value
    | x::xs -> applyMany xs (apply x value)

  let safeApply operation value =
    let unsafeResult = apply operation value
    if Seq.length unsafeResult > 4 then value
    else unsafeResult

  let rec safeApplyMany operations value =
    match operations with
    | [] -> value
    | x::xs -> safeApplyMany xs (safeApply x value)

  let parser =
    (digit .>>? pstring "->" .>>.? digit |>> fun (find, replace) -> Replace (Digit.parse find, Digit.parse replace))
    <|>
    (pchar '*' >>. digit |>> Digit.parse |>> Multiply)
    <|>
    (pchar '/' >>. digit |>> Digit.parse |>> Divide)
    <|>
    (digit |>> Digit.parse |>> Append)
    <|>
    (pstring "oct" >>% Octal)
    <|>
    (pstring "bksp" >>% Backspace)

let panelParser : Parser<_,unit> =
  pchar '[' >>. Operation.parser .>> pchar ']' .>> spaces
  |> many

let possiblePrograms maxLength panel =
  let rec impl panel length oneSteps prevSteps soFar =
    if length = maxLength then soFar
    else
      let thisLength =
        List.allPairs prevSteps oneSteps
        |> List.map (fun (xs,ys) -> List.append xs ys)
      impl panel (length+1) oneSteps thisLength (List.append thisLength soFar)
  let oneSteps = List.map List.singleton panel
  impl panel 1 oneSteps oneSteps oneSteps
  |> List.append [[]]

module Part1 =

  let runStr =
    parse panelParser
    >> possiblePrograms 3
    >> Seq.map (fun prog -> Operation.applyMany prog [0us])
    >> Seq.map Value.toInt
    >> Set.ofSeq
    >> Set.fold (+) 0L

  let run =
    System.IO.File.ReadAllText
    >> runStr

  run sampleFile |> printfn "Part 1 Sample: %A"
  run actualFile |> printfn "Part 1 Actual: %A"

// Initial attempt to brute force Part 2...
// This is too memory intensive and will need to either be optimized or use a new approach

// module Part2 =

//   let runStr =
//     parse panelParser
//     >> possiblePrograms 10
//     >> Seq.map (fun prog -> Operation.safeApplyMany prog [0us])
//     >> Seq.map Value.toInt
//     >> Set.ofSeq
//     >> Set.fold (+) 0L

//   let run =
//     System.IO.File.ReadAllText
//     >> runStr

//   run sampleFile |> printfn "Part 2 Sample: %A"
//   run actualFile |> printfn "Part 2 Actual: %A"
