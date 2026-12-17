module Tests.Day1

open System
open Xunit
open FsUnit.Xunit
open AOC2023.Common
open AOC2023.Day1

let sample = [
  57
  57
  55
  57
  76
  78
  57
  45
  43
  78
  43
  76
  43
  78
  57
  45
  57
  76
  43
  43
  76
]

[<Fact>]
let A_Sample () =
  sample
  |> top3
  |> should equal [57; 43; 76]

[<Fact>]
let A () =
  lines 1
  |> List.map int
  |> top3
  |> List.reduce ( * )
  |> should equal 43206436

[<Fact>]
let B_Sample () =
  sample
  |> bottom3
  |> should equal [55; 45; 78]

[<Fact>]
let sortBy () =
  lines 1
  |> List.map int
  |> bottom3
  |> List.reduce ( * )
  |> should equal 69086280