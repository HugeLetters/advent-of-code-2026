open Aoc.Infix

module Waypoint = struct
  type t = Red | Orange | Yellow | Green | Blue | Violet

  module Map = Map.Make (struct
    type nonrec t = t

    let compare = compare
  end)

  let waypoint_order = [ Red; Orange; Yellow; Green; Blue; Violet ]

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

  (** Infinite sequence of waypoints in order *)
  let path = waypoint_order |> List.to_seq |> Seq.cycle

  (** Walks to the next [waypoint]. Returns how many steps it took and remaining [path].
      [path] starts at waypoint you're standing at. *)
  let walk_to path waypoint =
    let rec aux path i =
      match path () with
      | Seq.Nil -> invalid_arg "Waypoint.walk_to: path terminated"
      | Seq.Cons (stop, _) when stop = waypoint -> (i + 1, path)
      | Seq.Cons (_, next) -> aux next (i + 1)
    in
    aux (Seq.drop 1 path) 0

  (** Optimizes a [program] for a given [path] - returns a list of pairs of waypoint and
      steps it produces optimized for the most steps *)
  let optimize program path =
    let choices = Aoc.Map.count (module Map) program in
    let rec aux choices path optimized =
      let best =
        Map.to_seq choices
        |> Seq.map (fun (waypoint, _) ->
            let steps, left = walk_to path waypoint in
            (waypoint, steps, left))
        |> Aoc.Seq.max_by (fun (_, steps, _) -> steps)
      in
      match best with
      | None -> List.rev optimized
      | Some (waypoint, steps, left) ->
          aux
            (Map.update waypoint
               (function Some v when v > 1 -> Some (v - 1) | _ -> None)
               choices)
            left
            ((waypoint, steps) :: optimized)
    in
    aux choices path []
end

module W = Waypoint

let parse = String.trim >> W.of_string

let part1 input =
  let total_walked, _ =
    parse input
    |> Seq.fold_left
         (fun (steps, path) instruction ->
           let walked, left = W.walk_to path instruction in
           (steps + walked, left))
         (0, W.path)
  in
  Int.to_string total_walked

let part2 input =
  let program = parse input in
  let result = W.optimize program W.path in
  (* print_endline (result |> List.map fst |> List.map W.to_string |> String.concat ":"); *)
  result |> List.map snd |> List.to_seq |> Aoc.Seq.sum |> Int.to_string
