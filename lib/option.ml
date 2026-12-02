let get_or fallback x = match x with Some x -> x | None -> fallback ()
