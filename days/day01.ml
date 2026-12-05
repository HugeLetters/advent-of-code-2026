open Aoc.Infix
module Int_map = Map.Make (Int)

let parse = Aoc.Seq.lines >> Seq.map int_of_string
let id_counts ids = Aoc.Map.count (module Int_map) ids

let get_top_three cmp list =
  id_counts list
  |> Int_map.to_list
  |> List.sort (fun a b -> cmp (snd a) (snd b))
  |> List.take 3
  |> List.map fst

let part1 input =
  parse input
  |> get_top_three (Fun.flip Int.compare)
  |> List.to_seq
  |> Aoc.Seq.product
  |> Int.to_string

let part2 input =
  parse input
  |> get_top_three Int.compare
  |> List.to_seq
  |> Aoc.Seq.product
  |> Int.to_string
