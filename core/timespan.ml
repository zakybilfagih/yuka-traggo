(* The logic of Traggo's time spans that is not SQL: the tag string of the
   web UI (tag/tagSelectorEntry.ts's tryAdd), timespan/tagcheck.go and the date headings of
   timespanutils.ts (moment's "dddd, LL"). *)

(** "key:value key2:value2" as (key, value) pairs; keys in lower case. *)
let parse_tags s =
  let tokens = String.split_on_char ' ' s |> List.concat_map (String.split_on_char '\t') |> List.filter (( <> ) "") in
  List.fold_left
    (fun acc token ->
      match acc with
      | Error _ -> acc
      | Ok l -> (
          match String.split_on_char ':' token with
          | [ k; v ] when v <> "" -> Ok ((String.lowercase_ascii k, v) :: l)
          | [ k ] | [ k; _ ] -> Error (`No_value (String.lowercase_ascii k))
          | _ -> Error (`Colons token)))
    (Ok []) tokens
  |> Result.map List.rev

let tags_to_string tags = String.concat " " (List.map (fun (k, v) -> k ^ ":" ^ v) tags)

(** timespan/tagcheck.go: each key once, and defined by the user. *)
let check_tags ~defined tags =
  let rec go seen = function
    | [] -> Ok ()
    | (k, _) :: _ when List.mem k seen -> Error (Printf.sprintf "tag '%s' is present multiple times" k)
    | (k, _) :: _ when not (List.mem k defined) -> Error (Printf.sprintf "tag '%s' does not exist" k)
    | (k, _) :: rest -> go (k :: seen) rest
  in
  go [] tags

let weekdays = [| "Sunday"; "Monday"; "Tuesday"; "Wednesday"; "Thursday"; "Friday"; "Saturday" |]

let months =
  [| "January"; "February"; "March"; "April"; "May"; "June"; "July"; "August"; "September"; "October"; "November"; "December" |]

(** The day of a wall-clock time (seconds, as if UTC), as days since the epoch. *)
let day t = int_of_float (Float.floor (t /. 86400.))

(** The heading of the day of [t], a wall-clock time; [today] is the day of now in the user's zone. *)
let heading ~today t =
  let tm = Unix.gmtime t in
  let d = Printf.sprintf "%s, %s %d, %d" weekdays.(tm.tm_wday) months.(tm.tm_mon) tm.tm_mday (tm.tm_year + 1900) in
  if day t = today then d ^ " (today)" else if day t = today - 1 then d ^ " (yesterday)" else d

(** A datetime-local value ("2026-11-27T09:00", seconds allowed) as a wall-clock time. *)
let of_local s =
  let s = String.map (fun c -> if c = 'T' then ' ' else c) (String.trim s) in
  Sqltime.of_string (if String.length s = 16 then s ^ ":00" else s)

let to_local t =
  let tm = Unix.gmtime t in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d" (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday tm.tm_hour tm.tm_min
