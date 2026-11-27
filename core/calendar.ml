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
let short_weekdays = [| "Sun"; "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat" |]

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

(** The column header, moment's "DD ddd": "27 Fri". *)
let column_header d = Printf.sprintf "%02d %s" (tm d).tm_mday short_weekdays.(weekday d)

(** moment's "LT" in English: "9:00 AM". *)
let lt t =
  let tm = Unix.gmtime t in
  let h = tm.tm_hour mod 12 in
  Printf.sprintf "%d:%02d %s" (if h = 0 then 12 else h) tm.tm_min (if tm.tm_hour < 12 then "AM" else "PM")

(** The axis label of the hour [h]. *)
let hour_label h = lt (Float.of_int (h * 3600))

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

let date_line ~start ~end_ ~has_end = lt start ^ " - " ^ if has_end then lt end_ else "now"

(** FullCalendar's placement of events that overlap on a day: each gets a
    lane, and all events of a group that overlaps get the group's count of
    lanes. [segs]: (start, end) sorted by start; the result is in the same
    order. An event without length still takes a lane. *)
let lanes segs =
  let arr = Array.of_list segs in
  let n = Array.length arr in
  let lane = Array.make n 0 and count = Array.make n 1 in
  let members = ref [] and ends = ref [||] and group_end = ref neg_infinity in
  let finish () =
    let k = Array.length !ends in
    List.iter (fun j -> count.(j) <- k) !members
  in
  Array.iteri
    (fun i (s, e) ->
      let e = Float.max e (s +. 1.) in
      if s >= !group_end then (
        finish ();
        members := [];
        ends := [||]);
      let rec free l = if l = Array.length !ends then None else if !ends.(l) <= s then Some l else free (l + 1) in
      let l =
        match free 0 with
        | Some l -> l
        | None ->
            ends := Array.append !ends [| e |];
            Array.length !ends - 1
      in
      !ends.(l) <- e;
      lane.(i) <- l;
      members := i :: !members;
      group_end := Float.max !group_end e)
    arr;
  finish ();
  List.init n (fun i -> (lane.(i), count.(i)))
