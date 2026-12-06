open Aoc.Infix

module Barcode = struct
  type code = Red | Orange | Yellow | Green | Blue | Violet | Any

  let of_char = function
    | 'r' -> Red
    | 'o' -> Orange
    | 'y' -> Yellow
    | 'g' -> Green
    | 'b' -> Blue
    | 'v' -> Violet
    | '?' -> Any
    | c -> invalid_arg (Printf.sprintf "Barcode.of_char: unknown code %C" c)

  let of_string = String.to_seq >> Seq.map of_char
  let of_lines = Aoc.Seq.lines >> Seq.map of_string
  let only_colored = Array.to_seqi >> Seq.filter (fun (_, c) -> c <> Any)
  let compatible a b = a = Any || b = Any || a = b

  let check_instruction_size colored size =
    let instruction = Array.init size (Fun.const Any) in
    let rec aux colored =
      match colored () with
      | Seq.Nil -> true
      | Seq.Cons ((i, code), rest) ->
          let slot = i mod size in
          let res = compatible code instruction.(slot) in
          if not res then false
          else begin
            instruction.(slot) <- code;
            aux rest
          end
    in
    aux colored

  let find_instruction_size barcode =
    let colored = only_colored barcode in
    let color_count =
      colored |> Seq.map snd |> List.of_seq |> List.sort_uniq compare |> List.length
    in
    let min_size = Int.max 1 color_count in
    let max_size = Array.length barcode in
    Aoc.Seq.range min_size (max_size - 1)
    |> Seq.find (fun size -> check_instruction_size colored size)
    |> Option.value ~default:max_size
end

module B = Barcode

let part1 input =
  B.of_lines input
  |> Seq.map (Array.of_seq >> B.find_instruction_size)
  |> Aoc.Seq.sum
  |> string_of_int

let part2 input =
  input
  |> String.replace_all ~sub:"\n" ~by:""
  |> B.of_string
  |> Array.of_seq
  |> B.find_instruction_size
  |> string_of_int
