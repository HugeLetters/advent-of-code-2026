open Aoc.Infix

module Waypoint = struct
  type t = Red | Orange | Yellow | Green | Blue | Violet

  let waypoint_order = [ Red; Orange; Yellow; Green; Blue; Violet ]

  let to_string = function
    | Red -> "red"
    | Orange -> "orange"
    | Yellow -> "yellow"
    | Green -> "green"
    | Blue -> "blue"
    | Violet -> "violet"

  let rank waypoint =
    match List.find_index (fun w -> w = waypoint) waypoint_order with
    | Some x -> x
    | None -> failwith "Waypoint.to_order: Waypoint is missing from waypoint_order"

  let furthest current choices =
    Seq.map (fun w -> (w, rank w - rank current)) choices
    |> Aoc.Seq.max_by snd
    |> Option.get
    |> fst

  let of_char = function
    | 'r' -> Red
    | 'o' -> Orange
    | 'y' -> Yellow
    | 'g' -> Green
    | 'b' -> Blue
    | 'v' -> Violet
    | c -> invalid_arg (Printf.sprintf "Waypoint.from_char: unknown waypoint %C" c)

  let of_string = String.to_seq >> Seq.map of_char

  (** Infinite sequence of waypoints in order *)
  let path = waypoint_order |> List.to_seq |> Seq.cycle

  (** Walks to the next waypoint. Returns how many steps it took and the remainin path.
      Path is a sequence of waypoints ahead of you *)
  let walk_to path waypoint =
    let rec aux path i =
      match path () with
      | Seq.Nil -> invalid_arg "Waypoint.walk_to: path terminated"
      | Seq.Cons (stop, next) when stop = waypoint -> (i + 1, next)
      | Seq.Cons (_, next) -> aux next (i + 1)
    in
    aux path 0

  let distance from destination =
    let steps, _ =
      walk_to (path |> Seq.drop_while (( <> ) from) |> Seq.drop 1) destination
    in
    steps

  let compare fn a b = fn a - fn b
end

module W = Waypoint

let part1 input =
  let total_walked, _ =
    String.trim input
    |> W.of_string
    |> Seq.fold_left
         (fun (steps, path) instruction ->
           let walked, left = W.walk_to path instruction in
           (steps + walked, left))
         (0, Seq.drop 1 W.path)
  in
  Int.to_string total_walked

let part2 input =
  let program = String.trim input |> W.of_string |> List.of_seq in
  let rec aux choices path optimized =
    match path () with
    | Seq.Nil -> invalid_arg "Waypoint.walk_to: path terminated"
    | Seq.Cons (w, path) -> (
        let sorted =
          choices
          |> List.map (fun c -> (c, W.distance w c))
          |> List.sort (Aoc.Fun.map_input snd (fun a b -> b - a))
        in
        match sorted with
        | [] -> optimized
        | ((next, _) as best) :: rest ->
            let _, left = W.walk_to path next in
            aux (List.map fst rest) (Seq.cons next left) (optimized @ [ best ]))
  in
  aux program W.path [] |> List.map snd |> List.to_seq |> Aoc.Seq.sum |> Int.to_string
