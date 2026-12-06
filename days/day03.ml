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

  let is_tree forest (row, col) =
    Option.bind (Aoc.Array.get_opt row forest) (Aoc.Array.get_opt col) = Some Tree

  let corners (row, col) (dr, dc) =
    [
      (row, col);
      (row + dr, col + dc);
      (row + dr - dc, col + dc + dr);
      (row - dc, col + dr);
    ]

  (** Checks for tree square at [coordinate] of [wiggle] offsets *)
  let check_square forest coordinate wiggle =
    List.for_all (is_tree forest) (corners coordinate wiggle)

  (** Counts tree-squares from lower left-most corner *)
  let get_coordinate_squares forest (row, col) tilt =
    if not (is_tree forest (row, col)) then 0
    else
      let row_wiggles = max_row forest - row |> Int.min tilt |> Aoc.Seq.range 0 in
      let col_wiggles = max_col forest - col |> Aoc.Seq.range 1 in
      Seq.concat_map (fun dr -> Seq.map (fun dc -> (dr, dc)) col_wiggles) row_wiggles
      |> Seq.filter (check_square forest (row, col))
      |> Seq.length

  let get_row_squares forest tilt row =
    Aoc.Seq.range 0 (max_col forest)
    |> Seq.map (fun col -> get_coordinate_squares forest (row, col) tilt)
    |> Aoc.Seq.sum

  let get_forest_squares tilt forest =
    Aoc.Seq.range 0 (max_row forest)
    |> Seq.map (get_row_squares forest tilt)
    |> Aoc.Seq.sum
end

module F = Forest

let part1 input = input |> F.of_string |> F.get_forest_squares 0 |> Int.to_string

let part2 input =
  input |> F.of_string |> F.get_forest_squares Int.max_int |> Int.to_string
