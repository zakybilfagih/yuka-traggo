(* Traggo's timeutils.ts timeRunning: pretty-ms 5 of the whole seconds with
   unitCount 2, without its leading "~" (so 0 gives "ms", as Traggo shows). *)

let text ?(units = 2) seconds =
  let s = max 0 (int_of_float seconds) in
  if s = 0 then "ms"
  else
    [ ("y", s / 31536000); ("d", s / 86400 mod 365); ("h", s / 3600 mod 24); ("m", s / 60 mod 60); ("s", s mod 60) ]
    |> List.filter (fun (_, n) -> n > 0)
    |> List.filteri (fun i _ -> i < units)
    |> List.map (fun (u, n) -> string_of_int n ^ u)
    |> String.concat " "

(** timeutils.ts's timeRunningCalendar, in the events of the calendar:
    "<1m", one unit below 1440 seconds (Traggo compares the seconds with the
    minutes of a day), else two. *)
let calendar seconds =
  let d = int_of_float seconds in
  if d < 60 then "<1m" else text ~units:(if d < 60 * 24 then 1 else 2) (Float.of_int d)

(** pretty-ms of whole seconds, every unit: the dashboards' tooltips and tables. *)
let pretty seconds = if int_of_float seconds <= 0 then "0ms" else text ~units:5 seconds
