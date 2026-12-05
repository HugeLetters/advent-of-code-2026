open Aoc.Infix

module Waypoint = struct
  type t = Red | Orange | Yellow | Green | Blue | Violet

  let color_count = 6

  module Map = Map.Make (struct
    type nonrec t = t

    let compare = compare
  end)

  let rank = function
    | Red -> 0
    | Orange -> 1
    | Yellow -> 2
    | Green -> 3
    | Blue -> 4
    | Violet -> 5

  let to_string = function
    | Red -> "red"
    | Orange -> "orange"
    | Yellow -> "yellow"
    | Green -> "green"
    | Blue -> "blue"
    | Violet -> "violet"

  let of_char = function
    | 'r' -> Red
    | 'o' -> Orange
    | 'y' -> Yellow
    | 'g' -> Green
    | 'b' -> Blue
    | 'v' -> Violet
    | c -> invalid_arg (Printf.sprintf "Waypoint.of_char: unknown waypoint %C" c)

  let of_string = String.to_seq >> Seq.map of_char

  (** Distance to [destination] waypoint from [current] waypoint. *)
  let distance current destination =
    let current_rank = rank current in
    let destination_rank = rank destination in
    ((destination_rank - current_rank + color_count - 1) mod color_count) + 1

  (** Optimizes a [program] starting at [current] waypoint to produce the most steps *)
  let optimize current program =
    let choices = Aoc.Map.count (module Map) program in
    let rec aux choices current optimized =
      let best =
        Map.to_seq choices
        |> Aoc.Seq.max_by (fun (waypoint, _) -> distance current waypoint)
      in
      match best with
      | None -> List.rev optimized
      | Some (waypoint, count) ->
          (* you should drain all the remaining same-color waypoints since they give the most steps *)
          let moves = List.init count (Fun.const waypoint) in
          aux (Map.remove waypoint choices) waypoint (moves @ optimized)
    in
    aux choices current []

  (** how many steps will a [program] produce from [current] waypoint *)
  let evaluate current program =
    Seq.fold_left
      (fun (steps, current) instruction ->
        let walked = distance current instruction in
        (steps + walked, instruction))
      (0, current) program
    |> fst
end

module W = Waypoint

let parse = String.trim >> W.of_string
let part1 input = parse input |> W.evaluate W.Red |> Int.to_string

let part2 input =
  let result = parse input |> W.optimize W.Red in
  (* print_endline (result |> List.map W.to_string |> String.concat ":"); *)
  result |> List.to_seq |> W.evaluate W.Red |> Int.to_string
