(* The calendar of Traggo's timespan/calendar/CalendarPage.tsx, which is
   FullCalendar 4 with three views: Week (timeGridWeek), 5 day (7 days from
   the current date without Saturday and Sunday) and Day. Days are counted
   since the epoch, and times are wall-clock seconds stored as if UTC, as
   the start_user_time of a span. *)

type view = Week | Five_day | Day

let view_of_string = function Some "5day" -> Five_day | Some "day" -> Day | _ -> Week
let view_to_string = function Week -> "week" | Five_day -> "5day" | Day -> "day"

(** The day of a wall-clock time. *)
let day t = int_of_float (Float.floor (t /. 86400.))

let day_start d = Float.of_int d *. 86400.

(** 0 is Sunday, as JavaScript's getDay and Go's time.Weekday. *)
let weekday d = ((d mod 7) + 7 + 4) mod 7

let tm d = Unix.gmtime (day_start d)

let date_to_string d =
  let t = tm d in
  Printf.sprintf "%04d-%02d-%02d" (t.tm_year + 1900) (t.tm_mon + 1) t.tm_mday

let date_of_string s =
  match String.split_on_char '-' s with
  | [ y; m; dd ] when String.length y = 4 -> (
      match (int_of_string_opt y, int_of_string_opt m, int_of_string_opt dd) with
      | Some y, Some m, Some dd when m >= 1 && m <= 12 && dd >= 1 && dd <= 31 ->
          (* Days from civil, without the local zone that Unix.mktime uses. *)
          let y = if m <= 2 then y - 1 else y in
          let era = (if y >= 0 then y else y - 399) / 400 in
          let yoe = y - (era * 400) in
          let mp = (m + 9) mod 12 in
          let doy = (((153 * mp) + 2) / 5) + dd - 1 in
          let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
          let d = (era * 146097) + doe - 719468 in
          if date_to_string d = s then Some d else None
      | _ -> None)
  | _ -> None

(** The days the view shows for the current date [date], and the length of
    the range in days (prev and next move by it). [first_day]: the first day
    of the week, 0 for Sunday. *)
let days ~view ~first_day date =
  match view with
  | Week ->
      let start = date - ((weekday date - first_day + 7) mod 7) in
      (List.init 7 (fun i -> start + i), 7)
  | Five_day -> (List.init 7 (fun i -> date + i) |> List.filter (fun d -> weekday d <> 0 && weekday d <> 6), 7)
  | Day -> ([ date ], 1)

let short_months = [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |]

(** FullCalendar's title: "Nov 23 – 29, 2026", "Nov 27 – Dec 3, 2026",
    "Dec 28, 2026 – Jan 3, 2027", or for a day "November 27, 2026". [first]
    and [last] are the first and the last day of the range. *)
let title ~view ~first ~last =
  let a = tm first and b = tm last in
  let y t = t.Unix.tm_year + 1900 in
  match view with
  | Day -> Printf.sprintf "%s %d, %d" Timespan.months.(a.tm_mon) a.tm_mday (y a)
  | Week | Five_day ->
      if y a <> y b then
        Printf.sprintf "%s %d, %d – %s %d, %d" short_months.(a.tm_mon) a.tm_mday (y a) short_months.(b.tm_mon) b.tm_mday (y b)
      else if a.tm_mon <> b.tm_mon then
        Printf.sprintf "%s %d – %s %d, %d" short_months.(a.tm_mon) a.tm_mday short_months.(b.tm_mon) b.tm_mday (y a)
      else Printf.sprintf "%s %d – %d, %d" short_months.(a.tm_mon) a.tm_mday b.tm_mday (y a)

(** The column header, moment's "DD ddd" in the date locale: "27 Fri". *)
let column_header ~locale d = App_shared.Locale.format locale "DD ddd" (day_start d)

(** moment's "LT" in the date locale: "9:00 AM", "09:00". *)
let lt ~locale t = App_shared.Locale.format locale "LT" t

(** The axis label of the hour [h]. *)
let hour_label ~locale h = lt ~locale (Float.of_int (h * 3600))

(** The part of [start, end_) on the day [d], in seconds since its start;
    [None] when the span is not on it. A span of no length shows on the day
    of its start, as FullCalendar does. *)
let segment ~start ~end_ d =
  let s0 = day_start d and s1 = day_start (d + 1) in
  let a = Float.max start s0 and b = Float.min end_ s1 in
  if b > a || (start = end_ && start >= s0 && start < s1) then Some (a -. s0, b -. s0) else None

(** What getElementContent of CalendarPage.tsx shows in an event, as data:
    the "9:00 AM - 10:00 AM" line, the duration on its right (spans that
    have ended), the tags and how many lines they get. *)
type content =
  | Single_title  (** The tags on one line, cut with an ellipsis. *)
  | Single_date  (** The date line alone (no tags). *)
  | Date_single  (** The date line, then the tags on one line. *)
  | Clamp of int  (** The tags only, over this many lines. *)
  | Date_clamp of int  (** The date line, then the tags over this many lines. *)

let content ~start ~end_ ~has_end ~title =
  let lines = int_of_float (Float.floor ((end_ -. start) /. 60.)) / 15 in
  if lines < 2 then if title <> "" then Single_title else Single_date
  else if lines = 2 then if has_end then Date_single else Clamp 2
  else Date_clamp (lines - 1)

let date_line ~locale ~start ~end_ ~has_end = lt ~locale start ^ " - " ^ if has_end then lt ~locale end_ else "now"

(** FullCalendar 4's placement of the events of a day (timegrid's
    computeSegHorizontals, with slotEventOverlap): each event takes the
    first level where it overlaps nothing, and the events that overlap it
    on later levels cascade to its right. [segs]: (start, end) sorted by
    start, then longest first; the result is in the same order:
    [(left, right, level, pressed)], [left] and [right] the fractions of
    the column left free on each side, [level] from 0 (the z-index is
    level + 1, and a level above 0 has a shadow), [pressed] when events
    overlap it to its right (FullCalendar then keeps 20px free for its
    resizer). As FullCalendar 4, the forward events are not sorted
    (its sortForwardSegs drops its result), and an event without length
    overlaps only the events around it. *)
let layout segs =
  let arr = Array.of_list segs in
  let n = Array.length arr in
  let collide i j =
    let a, b = arr.(i) and c, d = arr.(j) in
    b > c && a < d
  in
  let level = Array.make n 0 and levels = ref [||] in
  for i = 0 to n - 1 do
    let rec find l = if l = Array.length !levels || not (List.exists (collide i) !levels.(l)) then l else find (l + 1) in
    let l = find 0 in
    if l = Array.length !levels then levels := Array.append !levels [| [] |];
    !levels.(l) <- !levels.(l) @ [ i ];
    level.(i) <- l
  done;
  let nlevels = Array.length !levels in
  let forward =
    Array.init n (fun i ->
        List.concat (List.init (nlevels - level.(i) - 1) (fun k -> List.filter (collide i) !levels.(level.(i) + 1 + k))))
  in
  let fwd = Array.make n nan and back = Array.make n nan in
  let rec place i series_pressure series_coord =
    if Float.is_nan fwd.(i) then begin
      (match forward.(i) with
       | [] -> fwd.(i) <- 1.
       | f :: _ ->
           place f (series_pressure + 1) series_coord;
           fwd.(i) <- back.(f));
      back.(i) <- fwd.(i) -. ((fwd.(i) -. series_coord) /. Float.of_int (series_pressure + 1));
      List.iter (fun f -> place f 0 fwd.(i)) forward.(i)
    end
  in
  if nlevels > 0 then List.iter (fun i -> place i 0 0.) !levels.(0);
  List.init n (fun i ->
      let f = Float.min 1. (back.(i) +. ((fwd.(i) -. back.(i)) *. 2.)) in
      (back.(i), 1. -. f, level.(i), forward.(i) <> []))
