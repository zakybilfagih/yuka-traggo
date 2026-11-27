(* moment(t).fromNow() of moment.js 2, which Traggo's tables show: its
   default thresholds, rounding to the nearest unit. *)

let ago ~now t =
  let s = Float.abs (now -. t) in
  let r x = int_of_float (Float.round x) in
  let m = s /. 60. and h = s /. 3600. and d = s /. 86400. in
  let text =
    if r s < 45 then "a few seconds"
    else if r s < 90 then "a minute"
    else if r m < 45 then Printf.sprintf "%d minutes" (r m)
    else if r m < 90 then "an hour"
    else if r h < 22 then Printf.sprintf "%d hours" (r h)
    else if r h < 36 then "a day"
    else if r d < 26 then Printf.sprintf "%d days" (r d)
    else
      (* moment counts months and years by the calendar; 30.4375 days a month is its average. *)
      let months = d /. 30.4375 in
      if r d < 45 then "a month"
      else if r d < 320 then Printf.sprintf "%d months" (max 2 (r months))
      else if r d < 548 then "a year"
      else Printf.sprintf "%d years" (r (d /. 365.25))
  in
  if t > now then "in " ^ text else text ^ " ago"
