(* Requests to adventofcode.com, made with curl to keep a TLS stack out of the build. *)

let user_agent = "aoc-ocaml-runner (personal use)"
let non_empty x = match String.trim x with "" -> None | v -> Some v

let session () =
  Option.bind (Sys.getenv_opt "AOC_SESSION") non_empty
  |> Aoc.Option.or_else (fun () ->
      let home_file = Filename.concat (Sys.getenv "HOME") ".config/aoc/session" in

      List.find_map
        (fun x -> if Sys.file_exists x then x |> Fs.read |> non_empty else None)
        [ ".session"; home_file ])
  |> Aoc.Option.get_or (fun () ->
      Err.fail
        "No AoC session cookie. Copy the 'session' cookie from adventofcode.com into \
         ./.session")

(** Sends the request with extra curl [args]. Returns the HTTP status and body. *)
let request args url =
  let body_file = Filename.temp_file "aoc" ".body" in
  let argv =
    [ "curl"; "-sS"; "-A"; user_agent; "-b"; "session=" ^ session (); "-o"; body_file ]
    @ [ "-w"; "%{http_code}" ]
    @ args
    @ [ url ]
  in
  let ic = Unix.open_process_args_in "curl" (Array.of_list argv) in
  let status = In_channel.input_all ic in
  (match Unix.close_process_in ic with
  | Unix.WEXITED 0 -> ()
  | _ -> Err.fail "curl failed for %s" url);
  let body = Fs.read body_file in
  Sys.remove body_file;
  (int_of_string (String.trim status), body)
