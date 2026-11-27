(* Traggo's time/ (parse.go, range.go, interval.go) and the
   github.com/jmattheis/go-timemath v1.0.1 it uses: "now-1w/w" and RFC 3339
   dates, and the ranges of an interval. Traggo computes these on the wall
   clock (now.OmitTimeZone()), so a time here is wall-clock nanoseconds
   since the epoch, as if UTC, and the zone offset it was given in, which
   comparisons use as Go compares instants. Nanoseconds, because the end of
   a unit is ...59.999999999, which a float cannot hold. *)

type t = { ns : int; off : int  (** seconds east of UTC *) }

let second = 1_000_000_000
let of_wall_seconds ?(off = 0) s = { ns = int_of_float (Float.round (s *. 1e9)) / 1000 * 1000; off }

(** Go's time.Before and After: the instants. *)
let instant t = t.ns - (t.off * second)

let before a b = instant a < instant b
let after a b = instant a > instant b

let fdiv a b = if a >= 0 then a / b else -(((-a) + b - 1) / b)
let fmod a b = a - (b * fdiv a b)

type parts = { year : int; month : int; day : int; hour : int; minute : int; sec : int; nsec : int; wday : int }

let parts t =
  let secs = fdiv t.ns second and nsec = fmod t.ns second in
  let days = fdiv secs 86400 and s = fmod secs 86400 in
  let year, month, day = App_shared.Locale.civil_of_days days in
  { year; month; day; hour = s / 3600; minute = s / 60 mod 60; sec = s mod 60; nsec; wday = fmod (days + 4) 7 }

(** Go's time.Date, which normalizes a month or day out of its range
    (January 31 plus a month is March 3 or 2). *)
let date ~off ~year ~month ~day ~hour ~minute ~sec ~nsec =
  let year = year + fdiv (month - 1) 12 and month = fmod (month - 1) 12 + 1 in
  let days = App_shared.Locale.days_of_civil year month 1 + day - 1 in
  { ns = (((days * 86400) + (hour * 3600) + (minute * 60) + sec) * second) + nsec; off }

let with_parts t f =
  let p = f (parts t) in
  date ~off:t.off ~year:p.year ~month:p.month ~day:p.day ~hour:p.hour ~minute:p.minute ~sec:p.sec ~nsec:p.nsec

type unit_ = Year | Month | Week | Day | Hour | Minute | Second

let unit_of_char = function
  | 'y' -> Some Year
  | 'M' -> Some Month
  | 'w' -> Some Week
  | 'd' -> Some Day
  | 'h' -> Some Hour
  | 'm' -> Some Minute
  | 's' -> Some Second
  | _ -> None

let add u t n =
  match u with
  | Second -> { t with ns = t.ns + (n * second) }
  | Minute -> { t with ns = t.ns + (n * 60 * second) }
  | Hour -> { t with ns = t.ns + (n * 3600 * second) }
  | Day -> with_parts t (fun p -> { p with day = p.day + n })
  | Week -> with_parts t (fun p -> { p with day = p.day + (7 * n) })
  | Month -> with_parts t (fun p -> { p with month = p.month + n })
  | Year -> with_parts t (fun p -> { p with year = p.year + n })

let rec start_of u t ~weekday =
  match u with
  | Second -> t
  | Minute -> with_parts t (fun p -> { p with sec = 0; nsec = 0 })
  | Hour -> with_parts t (fun p -> { p with minute = 0; sec = 0; nsec = 0 })
  | Day -> with_parts t (fun p -> { p with hour = 0; minute = 0; sec = 0; nsec = 0 })
  | Week ->
      let rec back t = if (parts t).wday = weekday then t else back (add Day t (-1)) in
      start_of Day (back t) ~weekday
  | Month -> with_parts t (fun p -> { p with day = 1; hour = 0; minute = 0; sec = 0; nsec = 0 })
  | Year -> with_parts t (fun p -> { p with month = 1; day = 1; hour = 0; minute = 0; sec = 0; nsec = 0 })

let rec end_of u t ~weekday =
  let last = 999_999_999 in
  match u with
  | Second -> with_parts t (fun p -> { p with nsec = last })
  | Minute -> with_parts t (fun p -> { p with sec = 59; nsec = last })
  | Hour -> with_parts t (fun p -> { p with minute = 59; sec = 59; nsec = last })
  | Day -> with_parts t (fun p -> { p with hour = 23; minute = 59; sec = 59; nsec = last })
  | Week ->
      let rec fwd t = if (parts t).wday = weekday then t else fwd (add Day t 1) in
      end_of Day (fwd t) ~weekday
  | Month -> with_parts t (fun p -> { p with month = p.month + 1; day = 0; hour = 23; minute = 59; sec = 59; nsec = last })
  | Year -> with_parts t (fun p -> { p with month = 12; day = 31; hour = 23; minute = 59; sec = 59; nsec = last })

(** Go's time.Parse(time.RFC3339, s), which also takes a fraction of a second. *)
let parse_rfc3339 s =
  let n = String.length s in
  let digits i len =
    if i + len > n then None
    else
      let sub = String.sub s i len in
      if String.for_all (fun c -> c >= '0' && c <= '9') sub then Some (int_of_string sub) else None
  in
  let ch i c = i < n && s.[i] = c in
  if not (ch 4 '-' && ch 7 '-' && ch 10 'T' && ch 13 ':' && ch 16 ':') then None
  else
    match (digits 0 4, digits 5 2, digits 8 2, digits 11 2, digits 14 2, digits 17 2) with
    | Some year, Some month, Some day, Some hour, Some minute, Some sec
      when month >= 1 && month <= 12 && day >= 1
           && day <= App_shared.Locale.days_in_month year month
           && hour < 24 && minute < 60 && sec < 60 -> (
        let i = ref 19 and nsec = ref 0 in
        if ch !i '.' then begin
          let start = !i + 1 in
          incr i;
          while !i < n && s.[!i] >= '0' && s.[!i] <= '9' do incr i done;
          let f = String.sub s start (!i - start) in
          let f9 = if String.length f > 9 then String.sub f 0 9 else f ^ String.make (9 - String.length f) '0' in
          nsec := int_of_string f9
        end;
        let off =
          if ch !i 'Z' && !i + 1 = n then Some 0
          else if (ch !i '+' || ch !i '-') && n - !i = 6 && ch (!i + 3) ':' then
            match (digits (!i + 1) 2, digits (!i + 4) 2) with
            | Some oh, Some om when oh < 24 && om < 60 -> Some ((if s.[!i] = '-' then -1 else 1) * ((oh * 3600) + (om * 60)))
            | _ -> None
          else None
        in
        match off with
        | Some off -> Some (date ~off ~year ~month ~day ~hour ~minute ~sec ~nsec:!nsec)
        | None -> None)
    | _ -> None

(* go-timemath's Parse, with its messages. *)
let timemath_parse ~now value ~start_of:so ~weekday =
  let n = String.length value in
  if not (String.starts_with ~prefix:"now" value) then
    if
      let rec has i = i + 3 <= n && (String.sub value i 3 = "now" || has (i + 1)) in
      has 0
    then Error "'now' must be at the start"
    else Error "value must be a valid rfc3339 date or start with 'now'"
  else
    let rec go i result state =
      if i >= n then
        match state with
        | `Number _ -> Error "expected number at the end but got nothing"
        | `Unit _ -> Error "expected unit at the end but got nothing"
        | `Operation -> Ok result
      else
        match state with
        | `Operation -> (
            match value.[i] with
            | '/' -> go (i + 1) result (`Unit (`Divide, 0))
            | '+' -> go (i + 1) result (`Number `Add)
            | '-' -> go (i + 1) result (`Number `Subtract)
            | c -> Error (Printf.sprintf "expected operation / + - at index %d but was '%c'" i c))
        | `Number op ->
            if not (value.[i] >= '0' && value.[i] <= '9') then
              Error (Printf.sprintf "expected number at index %d but was %c" i value.[i])
            else
              (* As go-timemath: more digits only while one is left after them. *)
              let valid j = String.for_all (fun c -> c >= '0' && c <= '9') (String.sub value i (j - i)) in
              let rec len k = if n > i + k + 1 && valid (i + k + 1) then len (k + 1) else k in
              let k = len 1 in
              go (i + k) result (`Unit (op, int_of_string (String.sub value i k)))
        | `Unit (op, num) -> (
            match unit_of_char value.[i] with
            | None -> Error (Printf.sprintf "expected unit y M w d h m s at index %d but was '%c'" i value.[i])
            | Some u ->
                let result =
                  match op with
                  | `Subtract -> add u result (-num)
                  | `Add -> add u result num
                  | `Divide -> if so then start_of u result ~weekday else end_of u result ~weekday
                in
                go (i + 1) result `Operation)
    in
    go 3 now `Operation

(** time/parse.go's ParseTime: an RFC 3339 date, else relative to [now]. *)
let parse_time ~now value ~start_of ~weekday =
  match parse_rfc3339 value with Some t -> Ok t | None -> timemath_parse ~now value ~start_of ~weekday

(** time/parse.go's Validate. *)
let validate ~now value = Result.map ignore (parse_time ~now value ~start_of:true ~weekday:1)

type interval = Hourly | Daily | Weekly | Monthly | Yearly | Single

let intervals = [ Hourly; Daily; Weekly; Monthly; Yearly; Single ]

let interval_to_string = function
  | Hourly -> "hourly"
  | Daily -> "daily"
  | Weekly -> "weekly"
  | Monthly -> "monthly"
  | Yearly -> "yearly"
  | Single -> "single"

let interval_of_string s = List.find_opt (fun i -> interval_to_string i = s) intervals

(** The name of Traggo's GraphQL enum, which its selects show. *)
let interval_label = function
  | Hourly -> "Hourly"
  | Daily -> "Daily"
  | Weekly -> "Weekly"
  | Monthly -> "Monthly"
  | Yearly -> "Yearly"
  | Single -> "Single"

(* range.go's rangeForUnit *)
let range_for_unit from to_ u =
  let rec go from acc =
    if not (before from to_) then List.rev acc
    else
      let next = add Second (add u from 1) (-1) in
      let next = if after next to_ then to_ else next in
      go (add Second next 1) ((from, next) :: acc)
  in
  go from []

let ranges from to_ = function
  | Single -> [ (from, to_) ]
  | Hourly -> range_for_unit from to_ Hour
  | Daily -> range_for_unit from to_ Day
  | Weekly -> range_for_unit from to_ Week
  | Monthly -> range_for_unit from to_ Month
  | Yearly -> range_for_unit from to_ Year

(** time/parse.go's ParseRange; [start_of] and [end_of] the first and the
    last day of the week (0 for Sunday). *)
let parse_range ~now ~from ~to_ interval ~start_of ~end_of =
  match parse_time ~now from ~start_of:true ~weekday:start_of with
  | Error e -> Error ("range from: " ^ e)
  | Ok f -> (
      match parse_time ~now to_ ~start_of:false ~weekday:end_of with
      | Error e -> Error ("range to: " ^ e)
      | Ok t -> Ok (ranges f t interval))

(** The wall clock of [t] as go-sqlite3 writes a time.Time in UTC
    ("2006-01-02 15:04:05.999999999+00:00"), as Stats binds
    OmitTimeZone() times. *)
let to_sql t =
  let p = parts t in
  let frac =
    if p.nsec = 0 then ""
    else
      let f = Printf.sprintf "%09d" p.nsec in
      let k = ref 9 in
      while f.[!k - 1] = '0' do decr k done;
      "." ^ String.sub f 0 !k
  in
  Printf.sprintf "%04d-%02d-%02d %02d:%02d:%02d%s+00:00" p.year p.month p.day p.hour p.minute p.sec frac

(** RFC 3339 with the nanoseconds, for tests and titles. *)
let to_rfc3339 t =
  let p = parts t in
  let frac = if p.nsec = 0 then "" else Printf.sprintf ".%09d" p.nsec in
  let zone =
    if t.off = 0 then "Z"
    else Printf.sprintf "%c%02d:%02d" (if t.off < 0 then '-' else '+') (abs t.off / 3600) (abs t.off / 60 mod 60)
  in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d%s%s" p.year p.month p.day p.hour p.minute p.sec frac zone

(** The wall clock in seconds, as the rest of the clone keeps times. *)
let to_wall_seconds t = Float.of_int (fdiv t.ns 1000) /. 1e6
