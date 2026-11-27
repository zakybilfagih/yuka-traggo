(* Traggo's timeutils.ts timeRunning: pretty-ms 5 of the whole seconds with
   unitCount 2, without its leading "~" (so 0 gives "ms", as Traggo shows). *)

let text seconds =
  let s = max 0 (int_of_float seconds) in
  if s = 0 then "ms"
  else
    [ ("y", s / 31536000); ("d", s / 86400 mod 365); ("h", s / 3600 mod 24); ("m", s / 60 mod 60); ("s", s mod 60) ]
    |> List.filter (fun (_, n) -> n > 0)
    |> List.filteri (fun i _ -> i < 2)
    |> List.map (fun (u, n) -> string_of_int n ^ u)
    |> String.concat " "
