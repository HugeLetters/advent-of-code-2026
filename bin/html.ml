(* Just enough HTML handling to read AoC's reply to a submitted answer. *)

let find_sub s sub from =
  let n = String.length s and m = String.length sub in
  let rec go i =
    if i + m > n then None else if String.sub s i m = sub then Some i else go (i + 1)
  in
  go from

let strip_tags s =
  let b = Buffer.create (String.length s) in
  let in_tag = ref false in
  String.iter
    (function
      | '<' -> in_tag := true
      | '>' -> in_tag := false
      | c -> if not !in_tag then Buffer.add_char b c)
    s;
  Buffer.contents b

(** Plain text of the page's first <article>, if there is one. *)
let article page =
  find_sub page "<article>" 0
  |> Option.map (fun i ->
      let j = Option.value (find_sub page "</article>" i) ~default:(String.length page) in
      String.trim (strip_tags (String.sub page i (j - i))))
