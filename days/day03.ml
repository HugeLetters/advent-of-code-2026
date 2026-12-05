open Aoc.Infix

module Forest = struct
  type t = Tree | Ground

  let of_char = function
    | '#' -> Tree
    | '.' -> Ground
    | c -> invalid_arg (Printf.sprintf "Forest.of_char: unknown tile %C" c)

  let of_string = String.trim >> Aoc.Array.grid_map of_char
  let max_row forest = Array.length forest - 1
  let max_col forest = Array.length forest.(0) - 1

  (** Checks down-right for tree square of [size] at [row], [col] *)
  let check_square (row, col) size forest =
    forest.(row).(col) = Tree
    && forest.(row + size).(col) = Tree
    && forest.(row).(col + size) = Tree
    && forest.(row + size).(col + size) = Tree

  (** Counts all down-right tree-squares *)
  let get_coordinate_squares (row, col) forest =
    if forest.(row).(col) <> Tree then 0
    else
      let max_size = max_row forest - row |> Int.min (max_col forest - col) in
      Aoc.Seq.range 1 max_size
      |> Seq.filter (fun size -> check_square (row, col) size forest)
      |> Seq.length

  let get_row_squares forest row =
    Aoc.Seq.range 0 (max_col forest)
    |> Seq.map (fun col -> get_coordinate_squares (row, col) forest)
    |> Aoc.Seq.sum

  let get_forest_squares forest =
    Aoc.Seq.range 0 (max_row forest) |> Seq.map (get_row_squares forest) |> Aoc.Seq.sum
end

module F = Forest

let part1 input = input |> F.of_string |> F.get_forest_squares |> Int.to_string
let part2 _input = Aoc.todo
