open Aoc.Infix

module Forest = struct
  type t = Tree | Ground

  let of_char = function
    | '#' -> Tree
    | '.' -> Ground
    | c -> invalid_arg (Printf.sprintf "Forest.of_char: unknown tile %C" c)

  let of_string = String.trim >> Aoc.Grid.of_string_map of_char
  let max_row forest = Array.length forest - 1
  let max_col forest = Array.length forest.(0) - 1
  let is_tree forest (row, col) = forest.(row).(col) = Tree

  (** Checks for tree square at [coordinate] of [wiggle] offsets *)
  let check_square forest (row, col) (dr, dc) =
    is_tree forest (row, col)
    && is_tree forest (row + dr, col + dc)
    && is_tree forest (row + dr - dc, col + dr + dc)
    && is_tree forest (row - dc, col + dr)

  (** Counts tree-squares from lower left-most corner *)
  let get_coordinate_squares forest (row, col) tilt =
    if not (is_tree forest (row, col)) then 0
    else
      let row_lim = max_row forest - row in
      let col_lim = max_col forest - col in
      let dr_lim = row_lim |> Int.min tilt |> Int.min (col_lim - 1) in
      Aoc.Math.sum 0 dr_lim (fun dr ->
          let dc_lim = Int.min row (col_lim - dr) in
          Aoc.Math.sum 1 dc_lim (fun dc ->
              if check_square forest (row, col) (dr, dc) then 1 else 0))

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
