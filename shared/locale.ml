(* Traggo's date locales (provider/UserSettingsProvider.tsx's setLocale):
   the moment.js 2.30.1 locales en, en-au, en-gb and de, and en with a 24
   hour clock. Pure OCaml, so the islands format and parse as the server
   does. Times are wall-clock seconds stored as if UTC. *)

type t = American | American24h | German | Australian | British

(* The order of Traggo's GraphQL enum, which its select lists. *)
let all = [ American; American24h; German; Australian; British ]

let to_string = function
  | American -> "American"
  | American24h -> "American24h"
  | German -> "German"
  | Australian -> "Australian"
  | British -> "British"

(** setting/usersettings.go's toExternalDateLocale: the old English24h is
    American24h, anything else unknown American. *)
let of_string = function
  | "American24h" | "English24h" -> American24h
  | "German" -> German
  | "Australian" -> Australian
  | "British" -> British
  | _ -> American

(* Dates *)

type date = { year : int; month : int; day : int; wday : int; hour : int; minute : int; second : int }

(* Days since the epoch of a civil date, and back (H. Hinnant's algorithms). *)
let days_of_civil y m d =
  let y = if m <= 2 then y - 1 else y in
  let era = (if y >= 0 then y else y - 399) / 400 in
  let yoe = y - (era * 400) in
  let mp = (m + 9) mod 12 in
  let doy = (((153 * mp) + 2) / 5) + d - 1 in
  let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
  (era * 146097) + doe - 719468

let civil_of_days z =
  let z = z + 719468 in
  let era = (if z >= 0 then z else z - 146096) / 146097 in
  let doe = z - (era * 146097) in
  let yoe = (doe - (doe / 1460) + (doe / 36524) - (doe / 146096)) / 365 in
  let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
  let mp = ((5 * doy) + 2) / 153 in
  let d = doy - (((153 * mp) + 2) / 5) + 1 in
  let m = if mp < 10 then mp + 3 else mp - 9 in
  ((if m <= 2 then (yoe + (era * 400)) + 1 else yoe + (era * 400)), m, d)

let of_time t =
  let days = int_of_float (Float.floor (t /. 86400.)) in
  let s = int_of_float (Float.floor (t -. (Float.of_int days *. 86400.))) in
  let year, month, day = civil_of_days days in
  { year; month; day; wday = (((days mod 7) + 7 + 4) mod 7); hour = s / 3600; minute = s / 60 mod 60; second = s mod 60 }

let to_time d =
  (Float.of_int (days_of_civil d.year d.month d.day) *. 86400.) +. Float.of_int ((d.hour * 3600) + (d.minute * 60) + d.second)

let days_in_month y m =
  match m with
  | 2 -> if (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0 then 29 else 28
  | 4 | 6 | 9 | 11 -> 30
  | _ -> 31

(* Names *)

let english_months =
  [| "January"; "February"; "March"; "April"; "May"; "June"; "July"; "August"; "September"; "October"; "November"; "December" |]

let english_weekdays = [| "Sunday"; "Monday"; "Tuesday"; "Wednesday"; "Thursday"; "Friday"; "Saturday" |]
let german_months = [| "Januar"; "Februar"; "März"; "April"; "Mai"; "Juni"; "Juli"; "August"; "September"; "Oktober"; "November"; "Dezember" |]
let german_months_short = [| "Jan."; "Feb."; "März"; "Apr."; "Mai"; "Juni"; "Juli"; "Aug."; "Sep."; "Okt."; "Nov."; "Dez." |]
let german_weekdays = [| "Sonntag"; "Montag"; "Dienstag"; "Mittwoch"; "Donnerstag"; "Freitag"; "Samstag" |]
let german_weekdays_short = [| "So."; "Mo."; "Di."; "Mi."; "Do."; "Fr."; "Sa." |]
let months = function German -> german_months | _ -> english_months
let months_short = function German -> german_months_short | _ -> Array.map (fun m -> String.sub m 0 3) english_months
let weekdays = function German -> german_weekdays | _ -> english_weekdays
let weekdays_short = function German -> german_weekdays_short | _ -> Array.map (fun d -> String.sub d 0 3) english_weekdays

(* Formats *)

(** The locale's longDateFormat of [LT], [L], [LL], [LLL], [LLLL]. *)
let long_upper locale key =
  let lt, l, ll =
    match locale with
    | American -> ("h:mm A", "MM/DD/YYYY", "MMMM D, YYYY")
    | American24h -> ("HH:mm", "MM/DD/YYYY", "MMMM D, YYYY")
    | British -> ("HH:mm", "DD/MM/YYYY", "D MMMM YYYY")
    | Australian -> ("h:mm A", "DD/MM/YYYY", "D MMMM YYYY")
    | German -> ("HH:mm", "DD.MM.YYYY", "D. MMMM YYYY")
  in
  match key with
  | "LT" -> lt
  | "L" -> l
  | "LL" -> ll
  | "LLL" -> ll ^ " " ^ lt
  | "LLLL" -> "dddd, " ^ ll ^ " " ^ lt
  | _ -> key

(* The tokens of moment's format, the longest first. *)
let tokens =
  [ "LLLL"; "llll"; "YYYY"; "MMMM"; "dddd"; "LTS"; "LLL"; "lll"; "MMM"; "ddd"; "LT"; "LL"; "ll"; "MM"; "DD"; "HH"; "hh"; "mm"; "ss";
    "L"; "l"; "M"; "D"; "H"; "h"; "A"; "a" ]

let tokenize fmt =
  let n = String.length fmt in
  let rec go i lit acc =
    let flush acc = if lit = "" then acc else `Lit lit :: acc in
    if i >= n then List.rev (flush acc)
    else
      match List.find_opt (fun t -> i + String.length t <= n && String.sub fmt i (String.length t) = t) tokens with
      | Some t -> go (i + String.length t) "" (`Tok t :: flush acc)
      | None -> go (i + 1) (lit ^ String.make 1 fmt.[i]) acc
  in
  go 0 "" []

(** moment's format of a long date key: [l], [ll], [lll] and [llll] are
    their upper case one with MMMM, MM, DD and dddd shortened. *)
let rec long locale key =
  match key with
  | "l" | "ll" | "lll" | "llll" ->
      long locale (String.uppercase_ascii key)
      |> tokenize
      |> List.map (function
           | `Tok ("MMMM" | "MM" | "DD" | "dddd" as t) -> String.sub t 1 (String.length t - 1)
           | `Tok t -> t
           | `Lit s -> s)
      |> String.concat ""
  | "LTS" -> (
      match locale with American | Australian -> "h:mm:ss A" | _ -> "HH:mm:ss")
  | k -> long_upper locale k

(** [format locale pattern t]: moment's [t.format(pattern)] in the locale. *)
let rec format locale pattern t =
  let d = of_time t in
  let p2 = Printf.sprintf "%02d" in
  let h12 = if d.hour mod 12 = 0 then 12 else d.hour mod 12 in
  tokenize pattern
  |> List.map (function
       | `Lit s -> s
       | `Tok ("LT" | "LTS" | "L" | "LL" | "LLL" | "LLLL" | "l" | "ll" | "lll" | "llll" as k) -> format locale (long locale k) t
       | `Tok "YYYY" -> Printf.sprintf "%04d" d.year
       | `Tok "MMMM" -> (months locale).(d.month - 1)
       | `Tok "MMM" -> (months_short locale).(d.month - 1)
       | `Tok "MM" -> p2 d.month
       | `Tok "M" -> string_of_int d.month
       | `Tok "dddd" -> (weekdays locale).(d.wday)
       | `Tok "ddd" -> (weekdays_short locale).(d.wday)
       | `Tok "DD" -> p2 d.day
       | `Tok "D" -> string_of_int d.day
       | `Tok "HH" -> p2 d.hour
       | `Tok "H" -> string_of_int d.hour
       | `Tok "hh" -> p2 h12
       | `Tok "h" -> string_of_int h12
       | `Tok "mm" -> p2 d.minute
       | `Tok "ss" -> p2 d.second
       | `Tok "A" -> if d.hour < 12 then "AM" else "PM"
       | `Tok "a" -> if d.hour < 12 then "am" else "pm"
       | `Tok t -> t)
  |> String.concat ""

(** DateTimeSelector.tsx's format of the Fancy input: LT with its first A
    as a, after L when the date shows. *)
let input_format locale ~show_date =
  let lt = long locale "LT" in
  let time = match String.index_opt lt 'A' with Some i -> String.mapi (fun j c -> if j = i then 'a' else c) lt | None -> lt in
  if show_date then long locale "L" ^ " " ^ time else time

let twelve_hour locale = String.contains (long locale "LT") 'A'

(** Reads [text] typed in [pattern] (numbers and am/pm, literals between
    them as typed); the fields it lacks come from [default]. *)
let parse pattern ~default text =
  let d = of_time default in
  let n = String.length text in
  let skip_spaces i = let rec go i = if i < n && text.[i] = ' ' then go (i + 1) else i in go i in
  let number i max_len =
    let i = skip_spaces i in
    let rec go j = if j < n && j - i < max_len && text.[j] >= '0' && text.[j] <= '9' then go (j + 1) else j in
    let j = go i in
    if j = i then None else Some (int_of_string (String.sub text i (j - i)), j)
  in
  let rec go i toks (d, pm) =
    match toks with
    | [] -> if skip_spaces i = n then Some (d, pm) else None
    | `Lit s :: rest ->
        let s = String.trim s and i = skip_spaces i in
        let l = String.length s in
        if s = "" then go i rest (d, pm)
        else if i + l <= n && String.lowercase_ascii (String.sub text i l) = String.lowercase_ascii s then go (i + l) rest (d, pm)
        else None
    | `Tok ("A" | "a") :: rest -> (
        let i = skip_spaces i in
        match if i + 2 <= n then String.lowercase_ascii (String.sub text i 2) else "" with
        | "am" -> go (i + 2) rest (d, Some false)
        | "pm" -> go (i + 2) rest (d, Some true)
        | _ -> None)
    | `Tok t :: rest -> (
        let len = if t = "YYYY" then 4 else 2 in
        match number i len with
        | None -> None
        | Some (v, j) ->
            let d =
              match t with
              | "YYYY" -> { d with year = v }
              | "MM" | "M" -> { d with month = v }
              | "DD" | "D" -> { d with day = v }
              | "HH" | "H" | "hh" | "h" -> { d with hour = v }
              | "mm" -> { d with minute = v }
              | "ss" -> { d with second = v }
              | _ -> d
            in
            go j rest (d, pm))
  in
  match go 0 (tokenize pattern) (d, None) with
  | None -> None
  | Some (d, pm) ->
      let hour = match pm with Some true when d.hour < 12 -> d.hour + 12 | Some false when d.hour = 12 -> 0 | _ -> d.hour in
      let d = { d with hour } in
      if d.month < 1 || d.month > 12 || d.day < 1 || d.day > days_in_month d.year d.month || d.hour > 23 || d.minute > 59 then None
      else Some (to_time { d with second = 0 })

(* Relative time *)

(** moment(t).from(now): its default thresholds, rounding to the nearest unit. *)
let from_now locale ~now t =
  let s = Float.abs (now -. t) in
  let r x = int_of_float (Float.round x) in
  let m = s /. 60. and h = s /. 3600. and d = s /. 86400. in
  let key, n =
    if r s < 45 then (`s, 0)
    else if r s < 90 then (`m, 1)
    else if r m < 45 then (`mm, r m)
    else if r m < 90 then (`h, 1)
    else if r h < 22 then (`hh, r h)
    else if r h < 36 then (`d, 1)
    else if r d < 26 then (`dd, r d)
    else if r d < 45 then (`M, 1)
    (* moment counts months and years by the calendar; 30.4375 days a month is its average. *)
    else if r d < 320 then (`MM, max 2 (r (d /. 30.4375)))
    else if r d < 548 then (`y, 1)
    else (`yy, r (d /. 365.25))
  in
  let future = t > now in
  match locale with
  | German ->
      let text =
        match key with
        | `s -> "ein paar Sekunden"
        | `m -> "einer Minute"
        | `mm -> Printf.sprintf "%d Minuten" n
        | `h -> "einer Stunde"
        | `hh -> Printf.sprintf "%d Stunden" n
        | `d -> "einem Tag"
        | `dd -> Printf.sprintf "%d Tagen" n
        | `M -> "einem Monat"
        | `MM -> Printf.sprintf "%d Monaten" n
        | `y -> "einem Jahr"
        | `yy -> Printf.sprintf "%d Jahren" n
      in
      (if future then "in " else "vor ") ^ text
  | _ ->
      let text =
        match key with
        | `s -> "a few seconds"
        | `m -> "a minute"
        | `mm -> Printf.sprintf "%d minutes" n
        | `h -> "an hour"
        | `hh -> Printf.sprintf "%d hours" n
        | `d -> "a day"
        | `dd -> Printf.sprintf "%d days" n
        | `M -> "a month"
        | `MM -> Printf.sprintf "%d months" n
        | `y -> "a year"
        | `yy -> Printf.sprintf "%d years" n
      in
      if future then "in " ^ text else text ^ " ago"
