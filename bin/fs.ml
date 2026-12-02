(* File helpers. *)

let read path = In_channel.with_open_bin path In_channel.input_all
let write path s = Out_channel.with_open_bin path (fun oc -> output_string oc s)

(** The nearest directory at or above [dir] that contains dune-project. *)
let rec find_root dir =
  if Sys.file_exists (Filename.concat dir "dune-project") then dir
  else
    let parent = Filename.dirname dir in
    if parent = dir then Err.fail "Run this from inside the advent-of-code repo"
    else find_root parent
