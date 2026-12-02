(** Print a formatted message to stderr and exit with status 1. Works like
    [Printf.printf]: [Err.fail "No day %d" day]. *)
let fail fmt =
  Printf.ksprintf
    (fun s ->
      prerr_endline s;
      exit 1)
    fmt
