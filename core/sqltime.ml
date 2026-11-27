(* Times as go-sqlite3 writes a time.Time to a datetime column, which is
   how gorm stores them in Traggo: "2006-01-02 15:04:05.999999999-07:00",
   the fraction without trailing zeros. [of_string] also reads the other
   layouts go-sqlite3 accepts: a T or a space between date and time, no
   fraction, and Z or no zone for UTC. *)

let to_string t =
  let total = int_of_float (Float.round (t *. 1e6)) in
  let whole = total / 1_000_000 and micros = total mod 1_000_000 in
  let tm = Unix.gmtime (Float.of_int whole) in
  let frac =
    if micros = 0 then ""
    else
      let f = Printf.sprintf "%06d" micros in
      let n = ref (String.length f) in
      while !n > 0 && f.[!n - 1] = '0' do decr n done;
      "." ^ String.sub f 0 !n
  in
  Printf.sprintf "%04d-%02d-%02d %02d:%02d:%02d%s+00:00" (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday tm.tm_hour tm.tm_min
    tm.tm_sec frac

let of_string s =
  let s = String.trim s in
  let n = String.length s in
  let num i len = int_of_string_opt (String.sub s i len) in
  if n < 19 || (s.[10] <> ' ' && s.[10] <> 'T') then None
  else
    match (num 0 4, num 5 2, num 8 2, num 11 2, num 14 2, num 17 2) with
    | Some y, Some mo, Some d, Some h, Some mi, Some sec -> (
        let i = ref 19 and frac = ref 0. in
        if !i < n && s.[!i] = '.' then begin
          let start = !i + 1 in
          incr i;
          while !i < n && s.[!i] >= '0' && s.[!i] <= '9' do incr i done;
          frac := float_of_string ("0." ^ String.sub s start (!i - start))
        end;
        let offset =
          if !i = n then Some 0
          else
            match s.[!i] with
            | 'Z' when !i + 1 = n -> Some 0
            | ('+' | '-') as sign when n - !i = 6 && s.[!i + 3] = ':' -> (
                match (num (!i + 1) 2, num (!i + 4) 2) with
                | Some oh, Some om -> Some ((if sign = '-' then -1 else 1) * ((oh * 3600) + (om * 60)))
                | _ -> None)
            | _ -> None
        in
        match (offset, Ptime.of_date_time ((y, mo, d), ((h, mi, sec), 0))) with
        | Some off, Some p -> Some (Ptime.to_float_s p -. Float.of_int off +. !frac)
        | _ -> None)
    | _ -> None
