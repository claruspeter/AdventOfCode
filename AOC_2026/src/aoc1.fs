module AOC2023.Day1

open System
open AOC2023.Common

let top3 vals =
  vals
  |> List.countBy id
  |> List.sortByDescending snd
  |> List.take 3
  |> List.map fst

let bottom3 vals =
  vals
  |> List.countBy id
  |> List.sortBy snd
  |> List.take 3
  |> List.map fst