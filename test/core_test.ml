(* Tests of the core against Traggo v0.8.3: its schema (traggo-0.8.3-schema.sql
   is `sqlite3 traggo.db .schema` of a database the real Traggo 0.8.3 made),
   its bcrypt hashes, and its configuration. *)

open Traggo_core
open Caqti_request.Infix

let run p = Lwt_main.run p
let () = Mirage_crypto_rng_unix.use_default ()
let read file = In_channel.with_open_bin file In_channel.input_all

let temp_db () =
  let path = Filename.temp_file "traggo-test" ".db" in
  Sys.remove path;
  path

let q_schema =
  (Caqti_type.unit ->* Caqti_type.string) "SELECT sql FROM sqlite_master WHERE sql IS NOT NULL ORDER BY rowid"

let schema () =
  run (Db.use (fun (module C : Caqti_lwt.CONNECTION) -> C.collect_list q_schema ()))
  |> List.map (fun s -> s ^ ";")
  |> String.concat "\n"

let test_schema () =
  run (Db.connect (temp_db ()));
  Alcotest.(check string) "same as gorm's" (String.trim (read "traggo-0.8.3-schema.sql")) (schema ());
  (* A second start on the same database changes nothing. *)
  let before = schema () in
  run (Lwt_list.iter_s (fun sql -> Db.use (fun (module C : Caqti_lwt.CONNECTION) -> C.exec ((Caqti_type.unit ->. Caqti_type.unit) sql) ())) Db.schema);
  Alcotest.(check string) "idempotent" before (schema ())

let test_default_user () =
  run (Db.connect (temp_db ()));
  Alcotest.(check bool) "created" true (run (Db.create_default_user ~name:"admin" ~pass:"secret" ~strength:4));
  Alcotest.(check bool) "only once" false (run (Db.create_default_user ~name:"other" ~pass:"x" ~strength:4));
  match run (Db.user_by_name "admin") with
  | None -> Alcotest.fail "no admin"
  | Some u ->
      Alcotest.(check bool) "admin" true u.admin;
      Alcotest.(check bool) "password" true (Password.compare ~hash:u.pass "secret");
      Alcotest.(check bool) "wrong password" false (Password.compare ~hash:u.pass "admin")

(* The pass of the default admin/admin user of the real Traggo 0.8.3. *)
let traggo_hash = "$2a$10$uwite88UQ/8Ml557m/E.FOrMFFQBEYuWtMNg.J.P1sVsVRq.R1HIu"

let test_password () =
  Alcotest.(check bool) "Traggo's hash" true (Password.compare ~hash:traggo_hash "admin");
  Alcotest.(check bool) "Traggo's hash, wrong password" false (Password.compare ~hash:traggo_hash "admim");
  let h = Password.create ~strength:5 "pw" in
  Alcotest.(check string) "Go's $2a$ and the cost" "$2a$05$" (String.sub h 0 7);
  Alcotest.(check bool) "verifies" true (Password.compare ~hash:h "pw");
  Alcotest.(check bool) "garbage hash" false (Password.compare ~hash:"nope" "pw")

(* As the real Traggo 0.8.3 wrote created_at of a device: 2026-11-27 14:32:15.445167507 UTC. *)
let test_sqltime () =
  let t = Option.get (Sqltime.of_string "2026-11-27 14:32:15.445167507+00:00") in
  Alcotest.(check (float 1e-6)) "Traggo's" 1795789935.445167507 t;
  Alcotest.(check string) "written as go-sqlite3" "2026-11-27 14:32:15.445168+00:00" (Sqltime.to_string t);
  Alcotest.(check string) "no fraction" "2026-11-27 14:32:15+00:00" (Sqltime.to_string 1795789935.);
  Alcotest.(check string) "trailing zeros trimmed" "2026-11-27 14:32:15.5+00:00" (Sqltime.to_string 1795789935.5);
  Alcotest.(check (option (float 1e-6))) "offset" (Some 1795789935.) (Sqltime.of_string "2026-11-27 16:32:15+02:00");
  Alcotest.(check (option (float 1e-6))) "negative offset, T" (Some 1795789935.) (Sqltime.of_string "2026-11-27T09:02:15-05:30");
  Alcotest.(check (option (float 1e-6))) "Z" (Some 1795789935.) (Sqltime.of_string "2026-11-27 14:32:15Z");
  Alcotest.(check (option (float 1e-6))) "garbage" None (Sqltime.of_string "yesterday")

let test_devices () =
  run (Db.connect (temp_db ()));
  let u = run (Db.create_user ~name:"u" ~pass:"" ~admin:false) in
  let d = run (Db.create_device ~user_id:u.id ~name:"web ui" ~type_:Model.Long_expiry) in
  Alcotest.(check int) "token length" 20 (String.length d.token);
  Alcotest.(check bool) "token alphabet" true (String.for_all (fun c -> String.contains Db.chars c) d.token);
  (match run (Db.device_by_token d.token) with
  | Some d' ->
      Alcotest.(check int) "found" d.id d'.id;
      Alcotest.(check bool) "type" true (d'.type_ = Model.Long_expiry);
      Alcotest.(check (float 1e-5)) "created_at" d.created_at d'.created_at
  | None -> Alcotest.fail "not found");
  run (Db.delete_device d.id);
  Alcotest.(check bool) "deleted" true (run (Db.device_by_token d.token) = None)

(* auth/cleanup.go: Short and Long expire after their seconds without use, NoExpiry never. *)
let test_expiry () =
  run (Db.connect (temp_db ()));
  let u = run (Db.create_user ~name:"e" ~pass:"" ~admin:false) in
  let mk t = run (Db.create_device ~user_id:u.id ~name:"d" ~type_:t) in
  let short = mk Model.Short_expiry and long = mk Model.Long_expiry and never = mk Model.No_expiry in
  let now = short.active_at in
  let expired d at = Model.device_expired ~now:at d in
  Alcotest.(check bool) "short, 59 min" false (expired short (now +. 3540.));
  Alcotest.(check bool) "short, 61 min" true (expired short (now +. 3660.));
  Alcotest.(check bool) "long, 29 days" false (expired long (now +. (29. *. 86400.)));
  Alcotest.(check bool) "long, 31 days" true (expired long (now +. (31. *. 86400.)));
  Alcotest.(check bool) "never, 2 years" false (expired never (now +. (730. *. 86400.)));
  (* Using the short device later keeps it. *)
  run (Db.touch_device short.id ~now:(now +. 3000.));
  Alcotest.(check int) "cleanup at +1h" 0 (run (Db.delete_expired ~now:(now +. 3660.)));
  Alcotest.(check int) "cleanup at +2h" 1 (run (Db.delete_expired ~now:(now +. 7200.)));
  Alcotest.(check (list int)) "the two left" [ long.id; never.id ]
    (List.sort compare (List.map (fun (d : Model.device) -> d.id) (run (Db.devices_of_user u.id))))

(* moment.js 2's fromNow, at the edges of its thresholds. *)
(* Expected: moment 2.30.1 in node, with en, en (the 24h longDateFormat of
   UserSettingsProvider.tsx), de, en-au and en-gb; patterns "dddd, LL",
   "DD ddd", "LT", "L", "l", "lll", "llll", "LTS". *)
let test_locale () =
  let open App_shared.Locale in
  let pats = [ "dddd, LL"; "DD ddd"; "LT"; "L"; "l"; "lll"; "llll"; "LTS" ] in
  List.iter
    (fun (locale, t, expected) ->
      List.iter2
        (fun pat e -> Alcotest.(check string) (Printf.sprintf "%s %.0f %s" (to_string locale) t pat) e (format locale pat t))
        pats expected)
    [
(American, 1795770300., ["Friday, November 27, 2026"; "27 Fri"; "9:05 AM"; "11/27/2026"; "11/27/2026"; "Nov 27, 2026 9:05 AM"; "Fri, Nov 27, 2026 9:05 AM"; "9:05:00 AM"]);
(American, 1772323200., ["Sunday, March 1, 2026"; "01 Sun"; "12:00 AM"; "03/01/2026"; "3/1/2026"; "Mar 1, 2026 12:00 AM"; "Sun, Mar 1, 2026 12:00 AM"; "12:00:00 AM"]);
(American, 1709209800., ["Thursday, February 29, 2024"; "29 Thu"; "12:30 PM"; "02/29/2024"; "2/29/2024"; "Feb 29, 2024 12:30 PM"; "Thu, Feb 29, 2024 12:30 PM"; "12:30:00 PM"]);
(American, 946684740., ["Friday, December 31, 1999"; "31 Fri"; "11:59 PM"; "12/31/1999"; "12/31/1999"; "Dec 31, 1999 11:59 PM"; "Fri, Dec 31, 1999 11:59 PM"; "11:59:00 PM"]);
(American, 1777813620., ["Sunday, May 3, 2026"; "03 Sun"; "1:07 PM"; "05/03/2026"; "5/3/2026"; "May 3, 2026 1:07 PM"; "Sun, May 3, 2026 1:07 PM"; "1:07:00 PM"]);
(American24h, 1795770300., ["Friday, November 27, 2026"; "27 Fri"; "09:05"; "11/27/2026"; "11/27/2026"; "Nov 27, 2026 09:05"; "Fri, Nov 27, 2026 09:05"; "09:05:00"]);
(American24h, 1772323200., ["Sunday, March 1, 2026"; "01 Sun"; "00:00"; "03/01/2026"; "3/1/2026"; "Mar 1, 2026 00:00"; "Sun, Mar 1, 2026 00:00"; "00:00:00"]);
(American24h, 1709209800., ["Thursday, February 29, 2024"; "29 Thu"; "12:30"; "02/29/2024"; "2/29/2024"; "Feb 29, 2024 12:30"; "Thu, Feb 29, 2024 12:30"; "12:30:00"]);
(American24h, 946684740., ["Friday, December 31, 1999"; "31 Fri"; "23:59"; "12/31/1999"; "12/31/1999"; "Dec 31, 1999 23:59"; "Fri, Dec 31, 1999 23:59"; "23:59:00"]);
(American24h, 1777813620., ["Sunday, May 3, 2026"; "03 Sun"; "13:07"; "05/03/2026"; "5/3/2026"; "May 3, 2026 13:07"; "Sun, May 3, 2026 13:07"; "13:07:00"]);
(German, 1795770300., ["Freitag, 27. November 2026"; "27 Fr."; "09:05"; "27.11.2026"; "27.11.2026"; "27. Nov. 2026 09:05"; "Fr., 27. Nov. 2026 09:05"; "09:05:00"]);
(German, 1772323200., ["Sonntag, 1. März 2026"; "01 So."; "00:00"; "01.03.2026"; "1.3.2026"; "1. März 2026 00:00"; "So., 1. März 2026 00:00"; "00:00:00"]);
(German, 1709209800., ["Donnerstag, 29. Februar 2024"; "29 Do."; "12:30"; "29.02.2024"; "29.2.2024"; "29. Feb. 2024 12:30"; "Do., 29. Feb. 2024 12:30"; "12:30:00"]);
(German, 946684740., ["Freitag, 31. Dezember 1999"; "31 Fr."; "23:59"; "31.12.1999"; "31.12.1999"; "31. Dez. 1999 23:59"; "Fr., 31. Dez. 1999 23:59"; "23:59:00"]);
(German, 1777813620., ["Sonntag, 3. Mai 2026"; "03 So."; "13:07"; "03.05.2026"; "3.5.2026"; "3. Mai 2026 13:07"; "So., 3. Mai 2026 13:07"; "13:07:00"]);
(Australian, 1795770300., ["Friday, 27 November 2026"; "27 Fri"; "9:05 AM"; "27/11/2026"; "27/11/2026"; "27 Nov 2026 9:05 AM"; "Fri, 27 Nov 2026 9:05 AM"; "9:05:00 AM"]);
(Australian, 1772323200., ["Sunday, 1 March 2026"; "01 Sun"; "12:00 AM"; "01/03/2026"; "1/3/2026"; "1 Mar 2026 12:00 AM"; "Sun, 1 Mar 2026 12:00 AM"; "12:00:00 AM"]);
(Australian, 1709209800., ["Thursday, 29 February 2024"; "29 Thu"; "12:30 PM"; "29/02/2024"; "29/2/2024"; "29 Feb 2024 12:30 PM"; "Thu, 29 Feb 2024 12:30 PM"; "12:30:00 PM"]);
(Australian, 946684740., ["Friday, 31 December 1999"; "31 Fri"; "11:59 PM"; "31/12/1999"; "31/12/1999"; "31 Dec 1999 11:59 PM"; "Fri, 31 Dec 1999 11:59 PM"; "11:59:00 PM"]);
(Australian, 1777813620., ["Sunday, 3 May 2026"; "03 Sun"; "1:07 PM"; "03/05/2026"; "3/5/2026"; "3 May 2026 1:07 PM"; "Sun, 3 May 2026 1:07 PM"; "1:07:00 PM"]);
(British, 1795770300., ["Friday, 27 November 2026"; "27 Fri"; "09:05"; "27/11/2026"; "27/11/2026"; "27 Nov 2026 09:05"; "Fri, 27 Nov 2026 09:05"; "09:05:00"]);
(British, 1772323200., ["Sunday, 1 March 2026"; "01 Sun"; "00:00"; "01/03/2026"; "1/3/2026"; "1 Mar 2026 00:00"; "Sun, 1 Mar 2026 00:00"; "00:00:00"]);
(British, 1709209800., ["Thursday, 29 February 2024"; "29 Thu"; "12:30"; "29/02/2024"; "29/2/2024"; "29 Feb 2024 12:30"; "Thu, 29 Feb 2024 12:30"; "12:30:00"]);
(British, 946684740., ["Friday, 31 December 1999"; "31 Fri"; "23:59"; "31/12/1999"; "31/12/1999"; "31 Dec 1999 23:59"; "Fri, 31 Dec 1999 23:59"; "23:59:00"]);
(British, 1777813620., ["Sunday, 3 May 2026"; "03 Sun"; "13:07"; "03/05/2026"; "3/5/2026"; "3 May 2026 13:07"; "Sun, 3 May 2026 13:07"; "13:07:00"])
    ];
  (* The Fancy input: DateTimeSelector's format, typed back. *)
  let t = Option.get (App_shared.Date_input.of_local "2026-11-27T09:05") in
  Alcotest.(check string) "american time" "h:mm a" (input_format American ~show_date:false);
  Alcotest.(check string) "american date" "MM/DD/YYYY h:mm a" (input_format American ~show_date:true);
  Alcotest.(check string) "german date" "DD.MM.YYYY HH:mm" (input_format German ~show_date:true);
  Alcotest.(check string) "shown" "9:05 am" (format American (input_format American ~show_date:false) t);
  let parsed locale ~show_date text = Option.map (format locale "YYYY-MM-DD HH:mm") (parse (input_format locale ~show_date) ~default:t text) in
  Alcotest.(check (option string)) "pm keeps the date" (Some "2026-11-27 21:30") (parsed American ~show_date:false "9:30 pm");
  Alcotest.(check (option string)) "12 am" (Some "2026-11-27 00:15") (parsed American ~show_date:false "12:15 AM");
  Alcotest.(check (option string)) "12 pm" (Some "2026-11-27 12:15") (parsed American ~show_date:false "12:15 pm");
  Alcotest.(check (option string)) "us date" (Some "2026-12-01 08:00") (parsed American ~show_date:true "12/01/2026 8:00 am");
  Alcotest.(check (option string)) "german" (Some "2026-02-03 17:45") (parsed German ~show_date:true "03.02.2026 17:45");
  Alcotest.(check (option string)) "british d/m" (Some "2026-02-03 17:45") (parsed British ~show_date:true "03/02/2026 17:45");
  Alcotest.(check (option string)) "no 30 feb" None (parsed German ~show_date:true "30.02.2026 17:45");
  Alcotest.(check (option string)) "no minute 60" None (parsed British ~show_date:false "10:60");
  Alcotest.(check (option string)) "junk" None (parsed American ~show_date:false "soon");
  Alcotest.(check (option string)) "trailing junk" None (parsed British ~show_date:false "10:30x");
  Alcotest.(check bool) "civil round trip" true
    (List.for_all (fun d -> days_of_civil (let y, _, _ = civil_of_days d in y) (let _, m, _ = civil_of_days d in m) (let _, _, dd = civil_of_days d in dd) = d)
       [ -719468; -1; 0; 59; 11016; 20419; 2932896 ]);
  Alcotest.(check (list string)) "unknown locales" [ "American24h"; "American" ] (List.map (fun s -> to_string (of_string s)) [ "English24h"; "Klingon" ])

(* time/parse_test.go's TestParseRange and TestStuff, one for one (Monday
   first, Sunday last), and interval_test.go. *)
let test_parse_range () =
  let open Traggo_core.Timemath in
  let t s = Option.get (parse_rfc3339 s) in
  List.iter
    (fun (now, from, to_, interval, expected) ->
      let name = Printf.sprintf "now=%s;%s_to_%s;%s" now from to_ (interval_to_string interval) in
      match parse_range ~now:(t now) ~from ~to_ interval ~start_of:1 ~end_of:0 with
      | Error e -> Alcotest.fail (name ^ ": " ^ e)
      | Ok r -> Alcotest.(check (list (pair string string))) name expected (List.map (fun (a, b) -> (to_rfc3339 a, to_rfc3339 b)) r))
    [
("2019-05-13T15:55:23Z", "now-1d", "now", Single, [ ("2019-05-12T15:55:23Z", "2019-05-13T15:55:23Z") ]);
("2019-05-13T15:55:23Z", "now-1d", "2019-05-13T18:52:23Z", Single, [ ("2019-05-12T15:55:23Z", "2019-05-13T18:52:23Z") ]);
("2019-05-13T15:55:23Z", "now-1w", "now", Single, [ ("2019-05-06T15:55:23Z", "2019-05-13T15:55:23Z") ]);
("2019-05-13T15:55:23Z", "now-10d", "now", Single, [ ("2019-05-03T15:55:23Z", "2019-05-13T15:55:23Z") ]);
("2019-05-13T15:55:23Z", "now-1M", "now", Single, [ ("2019-04-13T15:55:23Z", "2019-05-13T15:55:23Z") ]);
("2019-05-13T15:55:23Z", "now-1y", "now", Single, [ ("2018-05-13T15:55:23Z", "2019-05-13T15:55:23Z") ]);
("2019-05-13T15:55:23Z", "now-5s-3m-5h-2d-2w-3M-1y", "now", Single, [ ("2018-01-27T10:52:18Z", "2019-05-13T15:55:23Z") ]);
("2019-05-13T15:55:23Z", "now/s", "now", Single, [ ("2019-05-13T15:55:23Z", "2019-05-13T15:55:23Z") ]);
("2019-05-13T15:55:23Z", "now/m", "now", Single, [ ("2019-05-13T15:55:00Z", "2019-05-13T15:55:23Z") ]);
("2019-05-13T15:55:23Z", "now/h", "now", Single, [ ("2019-05-13T15:00:00Z", "2019-05-13T15:55:23Z") ]);
("2019-05-13T15:55:23Z", "now/d", "now", Single, [ ("2019-05-13T00:00:00Z", "2019-05-13T15:55:23Z") ]);
("2019-05-15T15:55:23Z", "now/w", "now", Single, [ ("2019-05-13T00:00:00Z", "2019-05-15T15:55:23Z") ]);
("2019-05-15T15:55:23Z", "now/M", "now", Single, [ ("2019-05-01T00:00:00Z", "2019-05-15T15:55:23Z") ]);
("2019-05-15T15:55:23Z", "now/y", "now", Single, [ ("2019-01-01T00:00:00Z", "2019-05-15T15:55:23Z") ]);
("2019-05-13T15:55:23Z", "now", "now/s", Single, [ ("2019-05-13T15:55:23Z", "2019-05-13T15:55:23.999999999Z") ]);
("2019-05-13T15:55:23Z", "now", "now/m", Single, [ ("2019-05-13T15:55:23Z", "2019-05-13T15:55:59.999999999Z") ]);
("2019-05-13T15:55:23Z", "now", "now/h", Single, [ ("2019-05-13T15:55:23Z", "2019-05-13T15:59:59.999999999Z") ]);
("2019-05-13T15:55:23Z", "now", "now/d", Single, [ ("2019-05-13T15:55:23Z", "2019-05-13T23:59:59.999999999Z") ]);
("2019-05-13T15:55:23Z", "now", "now/d", Single, [ ("2019-05-13T15:55:23Z", "2019-05-13T23:59:59.999999999Z") ]);
("2019-05-15T15:55:23Z", "now", "now/w", Single, [ ("2019-05-15T15:55:23Z", "2019-05-19T23:59:59.999999999Z") ]);
("2019-05-15T15:55:23Z", "now", "now/M", Single, [ ("2019-05-15T15:55:23Z", "2019-05-31T23:59:59.999999999Z") ]);
("2019-05-15T15:55:23Z", "now", "now/y", Single, [ ("2019-05-15T15:55:23Z", "2019-12-31T23:59:59.999999999Z") ]);
("2019-05-15T15:55:23Z", "now-1y/y", "now-1y/y", Single, [ ("2018-01-01T00:00:00Z", "2018-12-31T23:59:59.999999999Z") ]);
("2019-05-15T15:55:23Z", "now-1w/w", "now-1w/w", Single, [ ("2019-05-06T00:00:00Z", "2019-05-12T23:59:59.999999999Z") ]);
("2019-05-15T15:55:23Z", "now-1w/w", "now-1w/w-2d", Single, [ ("2019-05-06T00:00:00Z", "2019-05-10T23:59:59.999999999Z") ]);
("2019-05-15T15:55:23Z", "now-1w/w+5d", "now-1w/w", Single, [ ("2019-05-11T00:00:00Z", "2019-05-12T23:59:59.999999999Z") ]);
("2019-05-13T15:55:23Z", "now-1d", "now", Yearly, [ ("2019-05-12T15:55:23Z", "2019-05-13T15:55:23Z") ]);
("2019-05-13T15:55:23Z", "now-1d", "now", Monthly, [ ("2019-05-12T15:55:23Z", "2019-05-13T15:55:23Z") ]);
("2019-05-13T15:55:23Z", "now-1d", "now", Weekly, [ ("2019-05-12T15:55:23Z", "2019-05-13T15:55:23Z") ]);
("2019-05-13T15:55:23Z", "now-5h/h", "now/h", Hourly,
  [ ("2019-05-13T10:00:00Z", "2019-05-13T10:59:59Z"); ("2019-05-13T11:00:00Z", "2019-05-13T11:59:59Z");
    ("2019-05-13T12:00:00Z", "2019-05-13T12:59:59Z"); ("2019-05-13T13:00:00Z", "2019-05-13T13:59:59Z");
    ("2019-05-13T14:00:00Z", "2019-05-13T14:59:59Z"); ("2019-05-13T15:00:00Z", "2019-05-13T15:59:59Z") ]);
("2019-05-13T15:55:23Z", "now-5d/d", "now/d", Daily,
  [ ("2019-05-08T00:00:00Z", "2019-05-08T23:59:59Z"); ("2019-05-09T00:00:00Z", "2019-05-09T23:59:59Z");
    ("2019-05-10T00:00:00Z", "2019-05-10T23:59:59Z"); ("2019-05-11T00:00:00Z", "2019-05-11T23:59:59Z");
    ("2019-05-12T00:00:00Z", "2019-05-12T23:59:59Z"); ("2019-05-13T00:00:00Z", "2019-05-13T23:59:59Z") ]);
("2019-02-13T15:55:23Z", "now-5M/M", "now/M", Monthly,
  [ ("2018-09-01T00:00:00Z", "2018-09-30T23:59:59Z"); ("2018-10-01T00:00:00Z", "2018-10-31T23:59:59Z");
    ("2018-11-01T00:00:00Z", "2018-11-30T23:59:59Z"); ("2018-12-01T00:00:00Z", "2018-12-31T23:59:59Z");
    ("2019-01-01T00:00:00Z", "2019-01-31T23:59:59Z"); ("2019-02-01T00:00:00Z", "2019-02-28T23:59:59Z") ]);
    ];
  let now = t "2019-05-13T15:55:23Z" in
  Alcotest.(check bool) "invalid" true (Result.is_error (validate ~now "invalid"));
  Alcotest.(check bool) "now-1d" true (Result.is_ok (validate ~now "now-1d"));
  Alcotest.(check bool) "invalid range" true (Result.is_error (parse_range ~now ~from:"invalid" ~to_:"invalid" Daily ~start_of:1 ~end_of:0));
  Alcotest.(check bool) "invalid to" true (Result.is_error (parse_range ~now ~from:"now-1d" ~to_:"invalid" Daily ~start_of:1 ~end_of:0));
  List.iter (fun i -> Alcotest.(check bool) "interval" true (interval_of_string (interval_to_string i) = Some i)) intervals;
  Alcotest.(check bool) "meh" true (interval_of_string "meh" = None);
  (* go-timemath's messages, which the forms show. *)
  let err v = match parse_time ~now v ~start_of:true ~weekday:1 with Error e -> e | Ok _ -> "ok" in
  Alcotest.(check (list string)) "messages"
    [ "'now' must be at the start"; "value must be a valid rfc3339 date or start with 'now'"; "expected operation / + - at index 3 but was 'x'";
      "expected number at index 4 but was d"; "expected unit y M w d h m s at index 5 but was 'x'";
      "expected number at the end but got nothing"; "expected unit at the end but got nothing"; "ok" ]
    (List.map err [ "x now"; "yesterday"; "nowx"; "now-d"; "now-1x"; "now-"; "now/"; "now-12d" ]);
  (* An RFC 3339 bound keeps its zone: Go compares instants, Stats binds the wall clock. *)
  let r = parse_range ~now ~from:"2019-05-13T10:00:00+07:00" ~to_:"2019-05-13T12:00:00+07:00" Hourly ~start_of:1 ~end_of:0 in
  Alcotest.(check (list string)) "zoned" [ "2019-05-13 10:00:00+00:00"; "2019-05-13 11:00:00+00:00" ]
    (List.map (fun (a, _) -> to_sql a) (Result.get_ok r));
  Alcotest.(check string) "to_sql nanos" "2019-05-13 23:59:59.999999999+00:00" (to_sql (end_of Day now ~weekday:0));
  Alcotest.(check string) "january 31 plus a month" "2019-03-03T00:00:00Z" (to_rfc3339 (add Month (t "2019-01-31T00:00:00Z") 1));
  Alcotest.(check bool) "no 30 february" true (parse_rfc3339 "2019-02-30T00:00:00Z" = None)

let test_relative_time () =
  let ago s = App_shared.Locale.from_now American ~now:1e9 (1e9 -. s) in
  List.iter
    (fun (s, expected) -> Alcotest.(check string) (string_of_float s) expected (ago s))
    [
      (10., "a few seconds ago"); (44., "a few seconds ago"); (45., "a minute ago"); (89., "a minute ago");
      (90., "2 minutes ago"); (44. *. 60., "44 minutes ago"); (45. *. 60., "an hour ago"); (90. *. 60., "2 hours ago");
      (21. *. 3600., "21 hours ago"); (22. *. 3600., "a day ago"); (36. *. 3600., "2 days ago"); (25. *. 86400., "25 days ago");
      (26. *. 86400., "a month ago"); (60. *. 86400., "2 months ago"); (400. *. 86400., "a year ago");
      (800. *. 86400., "2 years ago");
    ];
  Alcotest.(check string) "future" "in an hour" (App_shared.Locale.from_now American ~now:0. 3600.);
  (* Expected: moment 2.30.1's de locale in node. *)
  List.iter
    (fun (s, expected) -> Alcotest.(check string) ("de " ^ string_of_float s) expected (App_shared.Locale.from_now German ~now:1e9 (1e9 -. s)))
    [ (5., "vor ein paar Sekunden"); (50., "vor einer Minute"); (100., "vor 2 Minuten"); (3000., "vor einer Stunde");
      (7200., "vor 2 Stunden"); (90000., "vor einem Tag"); (259200., "vor 3 Tagen"); (3456000., "vor einem Monat");
      (34560000., "vor einem Jahr"); (69120000., "vor 2 Jahren"); (-172800., "in 2 Tagen") ]

(* user/remove.go: deleting a user deletes its devices, by the foreign keys. *)
let exec sql = run (Db.use (fun (module C : Caqti_lwt.CONNECTION) -> C.exec ((Caqti_type.unit ->. Caqti_type.unit) sql) ()))

(* setting/get_test.go and usersettings_test.go: defaults without a row,
   the stored strings, and unknown values as Traggo reads them. *)
let test_settings () =
  run (Db.connect (temp_db ()));
  let u = run (Db.create_user ~name:"s" ~pass:"" ~admin:false) in
  Alcotest.(check bool) "defaults" true (run (Db.settings u.id) = Model.default_settings);
  let s = { Model.theme = "GruvboxLight"; date_locale = App_shared.Locale.German; first_day = 0; input_style = Model.Native } in
  run (Db.save_settings u.id s);
  Alcotest.(check bool) "saved" true (run (Db.settings u.id) = s);
  run (Db.save_settings u.id { s with theme = "MaterialDark" });
  Alcotest.(check string) "updated" "MaterialDark" (run (Db.settings u.id)).theme;
  let rows = run (Db.use (fun (module C : Caqti_lwt.CONNECTION) ->
      C.collect_list ((Caqti_type.int ->* Caqti_type.(t4 string string string string))
        "SELECT theme, date_locale, first_day_of_the_week, date_time_input_style FROM user_settings WHERE user_id = ?") u.id)) in
  Alcotest.(check (list (pair (pair string string) (pair string string)))) "as Traggo stores them"
    [ (("MaterialDark", "German"), ("Sunday", "Native")) ] (List.map (fun (a, b, c, d) -> ((a, b), (c, d))) rows);
  exec (Printf.sprintf "UPDATE user_settings SET theme = 'Pink', date_locale = 'English24h', first_day_of_the_week = '', date_time_input_style = NULL WHERE user_id = %d" u.id);
  Alcotest.(check bool) "unknown values" true
    (run (Db.settings u.id) = { Model.theme = "GruvboxDark"; date_locale = App_shared.Locale.American24h; first_day = 0; input_style = Model.Fancy })

let test_user_delete () =
  run (Db.connect (temp_db ()));
  let u = run (Db.create_user ~name:"gone" ~pass:"" ~admin:false) in
  let keep = run (Db.create_user ~name:"kept" ~pass:"" ~admin:true) in
  let d = run (Db.create_device ~user_id:u.id ~name:"d" ~type_:Model.No_expiry) in
  let d2 = run (Db.create_device ~user_id:keep.id ~name:"d" ~type_:Model.No_expiry) in
  run (Db.update_user { keep with name = "renamed"; admin = false });
  run (Db.delete_user u.id);
  Alcotest.(check bool) "device gone" true (run (Db.device_by_token d.token) = None);
  Alcotest.(check bool) "other device kept" true (run (Db.device_by_token d2.token) <> None);
  Alcotest.(check (list (pair string bool))) "users" [ ("renamed", false) ]
    (List.map (fun (x : Model.user) -> (x.name, x.admin)) (run (Db.users ())))


(* tag/*.go: usages, lower-case keys, duplicates, rename carried into time
   spans and dashboard entries, delete refused while a dashboard uses it. *)
let test_tags () =
  run (Db.connect (temp_db ()));
  let u = run (Db.create_user ~name:"t" ~pass:"" ~admin:false) in
  let other = run (Db.create_user ~name:"o" ~pass:"" ~admin:false) in
  let ok = function Ok x -> x | Error e -> Alcotest.fail e in
  ignore (ok (run (Db.create_tag ~user_id:u.id ~key:"Project" ~color:"#e6b3b3")));
  ignore (ok (run (Db.create_tag ~user_id:u.id ~key:"type" ~color:"#3f51b5")));
  ignore (ok (run (Db.create_tag ~user_id:other.id ~key:"project" ~color:"#000000")));
  Alcotest.(check bool) "duplicate refused" true (Result.is_error (run (Db.create_tag ~user_id:u.id ~key:"project" ~color:"#fff")));
  Alcotest.(check bool) "space refused" true (Result.is_error (run (Db.create_tag ~user_id:u.id ~key:"a b" ~color:"#fff")));
  Alcotest.(check bool) "empty refused" true (Result.is_error (run (Db.create_tag ~user_id:u.id ~key:" " ~color:"#fff")));
  exec (Printf.sprintf "INSERT INTO time_spans (id, user_id, note) VALUES (1, %d, ''), (2, %d, ''), (3, %d, '')" u.id u.id other.id);
  exec "INSERT INTO time_span_tags VALUES (1, 'project', 'a'), (1, 'type', 'x'), (2, 'project', 'b'), (3, 'project', 'c')";
  let tags () = List.map (fun (t : Model.tag) -> (t.key, t.usages)) (run (Db.tags_of_user u.id)) in
  Alcotest.(check (list (pair string int))) "usages, most first, own spans only" [ ("project", 2); ("type", 1) ] (tags ());
  exec (Printf.sprintf "INSERT INTO dashboards (id, user_id, name) VALUES (1, %d, 'Work')" u.id);
  exec "INSERT INTO dashboard_entries (id, dashboard_id, title, keys) VALUES (1, 1, 'Weekly', 'type,project')";
  ok (run (Db.update_tag ~user_id:u.id ~key:"project" ~new_key:"Proj" ~color:"#111111"));
  Alcotest.(check (list (pair string int))) "renamed" [ ("proj", 2); ("type", 1) ] (tags ());
  let q = (Caqti_type.unit ->* Caqti_type.string) "SELECT key FROM time_span_tags WHERE time_span_id = 3" in
  Alcotest.(check (list string)) "other user's spans untouched" [ "project" ]
    (run (Db.use (fun (module C : Caqti_lwt.CONNECTION) -> C.collect_list q ())));
  let q = (Caqti_type.unit ->! Caqti_type.string) "SELECT keys FROM dashboard_entries WHERE id = 1" in
  Alcotest.(check string) "entry keys renamed" "type,proj" (run (Db.use (fun (module C : Caqti_lwt.CONNECTION) -> C.find q ())));
  Alcotest.(check bool) "rename onto existing refused" true
    (Result.is_error (run (Db.update_tag ~user_id:u.id ~key:"proj" ~new_key:"type" ~color:"#111111")));
  (match run (Db.delete_tag ~user_id:u.id "type") with
  | Error m -> Alcotest.(check string) "used" "tag 'type' is used in dashboard 'Work' entry 'Weekly', remove this reference before deleting the tag" m
  | Ok () -> Alcotest.fail "deleted a tag a dashboard uses");
  exec "DELETE FROM dashboard_entries";
  ok (run (Db.delete_tag ~user_id:u.id "type"));
  Alcotest.(check (list (pair string int))) "deleted with its span tags" [ ("proj", 2) ] (tags ());
  let q = (Caqti_type.unit ->! Caqti_type.int) "SELECT COUNT(*) FROM time_span_tags WHERE key = 'type'" in
  Alcotest.(check int) "no span tag left" 0 (run (Db.use (fun (module C : Caqti_lwt.CONNECTION) -> C.find q ())))

(* TagChip's text color, checked against the npm get-best-contrast-color,
   and the colors of SliderPicker. *)
let test_color () =
  let open App_shared in
  List.iter
    (fun (c, expected) -> Alcotest.(check string) c expected (Color.text_on c))
    [ ("#e6b3b3", "#000"); ("#3f51b5", "#fff"); ("#4caf50", "#000"); ("#777777", "#000"); ("#000000", "#fff"); ("#ffffff", "#000") ];
  Alcotest.(check string) "hsl red" "#ff0000" (Color.hex_of_hsl 0. 1. 0.5);
  Alcotest.(check string) "hsl blue" "#0000ff" (Color.hex_of_hsl 240. 1. 0.5);
  Alcotest.(check (float 0.5)) "hue of blue" 240. (Color.hue "#0000ff");
  Alcotest.(check (float 0.5)) "hue of #e6b3b3" 0. (Color.hue "#e6b3b3");
  (* Expected: color-hash 1.0.3 run in node, and the events of the reference. *)
  List.iter
    (fun (s, bold_dark, none_dark, bold_light, none_light) ->
      Alcotest.(check string) ("dark bold " ^ s) bold_dark (Color.calculate ~dark:true `Bold s);
      Alcotest.(check string) ("dark none " ^ s) none_dark (Color.calculate ~dark:true `None s);
      Alcotest.(check string) ("light bold " ^ s) bold_light (Color.calculate ~dark:false `Bold s);
      Alcotest.(check string) ("light none " ^ s) none_light (Color.calculate ~dark:false `None s))
    [
      ("project:traggo type:code", "#783a6c", "#ac539a", "#cc66b8", "#993385");
      ("project:traggo", "#41783a", "#5dac53", "#72cc66", "#3f9933");
      ("type:meeting", "#4e3a78", "#6f53ac", "#8666cc", "#533399");
      ("", "#3a783a", "#53ac53", "#66cc66", "#339933");
      ("caf\xc3\xa9:\xc3\xbc \xf0\x9f\x98\x80", "#66783a", "#91ac53", "#adcc66", "#7a9933");
      (String.make 40 'a', "#3a3b78", "#5354ac", "#6668cc", "#333599");
    ];
  (* Expected: Material UI 4.6.1's getContrastRatio in node. *)
  List.iter
    (fun (c, expected) -> Alcotest.(check string) ("contrast " ^ c) expected (Color.contrast_text c))
    [ ("#783a6c", "#fff"); ("#cc66b8", "#fff"); ("#72cc66", "rgba(0, 0, 0, 0.87)"); ("#adcc66", "rgba(0, 0, 0, 0.87)"); ("#8666cc", "#fff") ]

(* The views of the reference calendar on Friday 2026-11-27, Monday first. *)
let test_calendar () =
  let open Traggo_core.Calendar in
  let date s = Option.get (date_of_string s) in
  let range view d first_day =
    let ds, _ = days ~view ~first_day (date d) in
    (List.map date_to_string ds, title ~view ~first:(List.hd ds) ~last:(List.hd ds + if view = Day then 0 else 6))
  in
  let check name (days, t) (days', t') =
    Alcotest.(check (list string)) (name ^ " days") days days';
    Alcotest.(check string) (name ^ " title") t t'
  in
  Alcotest.(check int) "friday" 5 (weekday (date "2026-11-27"));
  check "week" (range Week "2026-11-27" 1)
    ([ "2026-11-23"; "2026-11-24"; "2026-11-25"; "2026-11-26"; "2026-11-27"; "2026-11-28"; "2026-11-29" ], "Nov 23 – 29, 2026");
  check "week from sunday" (range Week "2026-11-27" 0)
    ([ "2026-11-22"; "2026-11-23"; "2026-11-24"; "2026-11-25"; "2026-11-26"; "2026-11-27"; "2026-11-28" ], "Nov 22 – 28, 2026");
  check "5 day" (range Five_day "2026-11-27" 1)
    ([ "2026-11-27"; "2026-11-30"; "2026-12-01"; "2026-12-02"; "2026-12-03" ], "Nov 27 – Dec 3, 2026");
  check "day" (range Day "2026-11-27" 1) ([ "2026-11-27" ], "November 27, 2026");
  check "new year" (range Week "2026-12-31" 1)
    ([ "2026-12-28"; "2026-12-29"; "2026-12-30"; "2026-12-31"; "2027-01-01"; "2027-01-02"; "2027-01-03" ], "Dec 28, 2026 – Jan 3, 2027");
  Alcotest.(check (option int)) "no 30 February" None (date_of_string "2026-02-30");
  Alcotest.(check (option string)) "leap day" (Some "2024-02-29") (Option.map date_to_string (date_of_string "2024-02-29"));
  Alcotest.(check (option int)) "junk" None (date_of_string "27-11-2026");
  Alcotest.(check string) "header" "27 Fri" (column_header ~locale:App_shared.Locale.American (date "2026-11-27"));
  Alcotest.(check string) "header pads" "01 Tue" (column_header ~locale:App_shared.Locale.American (date "2026-12-01"));
  Alcotest.(check (list string)) "LT" [ "12:00 AM"; "9:00 AM"; "12:00 PM"; "1:05 PM" ] (List.map (lt ~locale:App_shared.Locale.American) [ 0.; 32400.; 43200.; 47100. ]);
  (* 23:00 to 01:00 is on two days; a span that ends at midnight is not on the next. *)
  let d = date "2026-11-27" in
  let st = day_start d +. 82800. in
  Alcotest.(check (option (pair (float 0.) (float 0.)))) "first day" (Some (82800., 86400.)) (segment ~start:st ~end_:(st +. 7200.) d);
  Alcotest.(check (option (pair (float 0.) (float 0.)))) "next day" (Some (0., 3600.)) (segment ~start:st ~end_:(st +. 7200.) (d + 1));
  Alcotest.(check (option (pair (float 0.) (float 0.)))) "ends at midnight" None (segment ~start:st ~end_:(st +. 3600.) (d + 1));
  (* The reference's events: 1h clamps the tags to 3 lines, 2h 30m to 9, a
     timer of 3h 29m to 12; 30 minutes is the date and one line. *)
  let lines dur has_end = content ~start:0. ~end_:dur ~has_end ~title:"project:yuka" in
  Alcotest.(check bool) "1h" true (lines 3600. true = Date_clamp 3);
  Alcotest.(check bool) "2h 30m" true (lines 9000. true = Date_clamp 9);
  Alcotest.(check bool) "timer" true (lines 12540. false = Date_clamp 12);
  Alcotest.(check bool) "30m" true (lines 1800. true = Date_single);
  Alcotest.(check bool) "30m timer" true (lines 1800. false = Clamp 2);
  Alcotest.(check bool) "29m" true (lines 1740. true = Single_title);
  Alcotest.(check bool) "untagged" true (content ~start:0. ~end_:600. ~has_end:true ~title:"" = Single_date);
  Alcotest.(check string) "date line" "2:00 PM - 4:30 PM" (date_line ~locale:App_shared.Locale.American ~start:50400. ~end_:59400. ~has_end:true);
  Alcotest.(check string) "timer line" "8:00 PM - now" (date_line ~locale:App_shared.Locale.American ~start:72000. ~end_:84540. ~has_end:false);
  (* FullCalendar 4: A, B and C start one after the other and overlap; D
     overlaps nothing. As Traggo shows 12:58, 12:59 and 1:00 PM. *)
  Alcotest.(check (list string)) "layout"
    [ "0.0000 0.3333 0 pressed"; "0.3333 0.0000 1 pressed"; "0.6667 0.0000 2 free"; "0.0000 0.0000 0 free" ]
    (List.map
       (fun (l, r, lv, p) -> Printf.sprintf "%.4f %.4f %d %s" l r lv (if p then "pressed" else "free"))
       (layout [ (0., 10.); (1., 10.); (2., 3.); (20., 30.) ]));
  Alcotest.(check (list string)) "timeRunningCalendar" [ "<1m"; "16m"; "1h"; "2h 30m"; "3h 29m" ]
    (List.map App_shared.Duration.calendar [ 59.; 1000.; 3600.; 9000.; 12540. ])

(* Spans stored as the real Traggo 0.8.3 stored createTimeSpan(start:
   2026-11-27T09:00:00+07:00, end: 10:00): see the reference database. *)
let test_spans () =
  run (Db.connect (temp_db ()));
  let u = run (Db.create_user ~name:"s" ~pass:"" ~admin:false) in
  let ok = function Ok x -> x | Error e -> Alcotest.fail e in
  ignore (ok (run (Db.create_tag ~user_id:u.id ~key:"project" ~color:"#fff")));
  let start = Option.get (Sqltime.of_string "2026-11-27 02:00:00+00:00") in
  let id = ok (run (Db.create_span ~user_id:u.id ~start ~end_:(Some (start +. 3600.)) ~offset:25200 ~tags:[ ("project", "traggo") ] ~note:"")) in
  let q = (Caqti_type.int ->! Caqti_type.(t4 string string string int))
      "SELECT start_utc, end_utc, start_user_time, offset_utc FROM time_spans WHERE id = ?" in
  let a, b, c, d = run (Db.use (fun (module C : Caqti_lwt.CONNECTION) -> C.find q id)) in
  Alcotest.(check (list string)) "as Traggo stores it"
    [ "2026-11-27 02:00:00+00:00"; "2026-11-27 03:00:00+00:00"; "2026-11-27 09:00:00+00:00"; "25200" ]
    [ a; b; c; string_of_int d ];
  Alcotest.(check bool) "end before start" true
    (Result.is_error (run (Db.create_span ~user_id:u.id ~start ~end_:(Some (start -. 1.)) ~offset:0 ~tags:[] ~note:"")));
  Alcotest.(check bool) "unknown tag" true
    (Result.is_error (run (Db.create_span ~user_id:u.id ~start ~end_:None ~offset:0 ~tags:[ ("nope", "x") ] ~note:"")));
  Alcotest.(check bool) "duplicate key" true
    (Result.is_error (run (Db.create_span ~user_id:u.id ~start ~end_:None ~offset:0 ~tags:[ ("project", "a"); ("project", "b") ] ~note:"")));
  let timer = ok (run (Db.create_span ~user_id:u.id ~start:(start +. 7200.) ~end_:None ~offset:0 ~tags:[ ("project", "yuka") ] ~note:"n")) in
  Alcotest.(check (list int)) "timers" [ timer ] (List.map (fun (s : Model.time_span) -> s.id) (run (Db.timers u.id)));
  Alcotest.(check (list int)) "done" [ id ] (List.map (fun (s : Model.time_span) -> s.id) (run (Db.done_spans ~user_id:u.id ~limit:30 ~offset:0)));
  ok (run (Db.stop_span ~user_id:u.id ~id:timer ~end_:(start +. 9000.) ~offset:0));
  Alcotest.(check bool) "stopped twice" true (Result.is_error (run (Db.stop_span ~user_id:u.id ~id:timer ~end_:(start +. 9000.) ~offset:0)));
  (match run (Db.span_by_id ~user_id:u.id timer) with
  | Some s ->
      Alcotest.(check (list (pair string string))) "tags kept" [ ("project", "yuka") ] s.span_tags;
      Alcotest.(check string) "note kept" "n" s.note
  | None -> Alcotest.fail "gone");
  ok (run (Db.update_span ~user_id:u.id ~id ~start ~end_:(Some (start +. 60.)) ~offset:3600 ~tags:[] ~note:"x"));
  (match run (Db.span_by_id ~user_id:u.id id) with
  | Some s ->
      Alcotest.(check (list (pair string string))) "tags replaced" [] s.span_tags;
      Alcotest.(check (float 0.1)) "user time" (start +. 3600.) s.start_user
  | None -> Alcotest.fail "gone");
  Alcotest.(check (list string)) "suggest" [ "yuka" ] (run (Db.suggest_values ~user_id:u.id ~key:"project" "UK"));
  let other = run (Db.create_user ~name:"o2" ~pass:"" ~admin:false) in
  Alcotest.(check bool) "other user cannot delete" true (Result.is_error (run (Db.delete_span ~user_id:other.id id)));
  ok (run (Db.delete_span ~user_id:u.id id));
  Alcotest.(check bool) "deleted" true (run (Db.span_by_id ~user_id:u.id id) = None)

(* The tag string, pretty-ms 5 (checked with node), and the date headings. *)
let test_timespan_text () =
  Alcotest.(check bool) "parse" true (Timespan.parse_tags " Project:traggo  type:code " = Ok [ ("project", "traggo"); ("type", "code") ]);
  Alcotest.(check bool) "no value" true (Timespan.parse_tags "project" = Error (`No_value "project"));
  Alcotest.(check bool) "colons" true (Timespan.parse_tags "a:b:c" = Error (`Colons "a:b:c"));
  List.iter
    (fun (s, e) -> Alcotest.(check string) (string_of_int s) e (App_shared.Duration.text (Float.of_int s)))
    [ (30, "30s"); (90, "1m 30s"); (3600, "1h"); (3725, "1h 2m"); (90061, "1d 1h"); (0, "ms") ];
  let t = Option.get (Sqltime.of_string "2026-11-27 09:00:00") in
  let today = Timespan.day t in
  Alcotest.(check string) "today" "Friday, November 27, 2026 (today)" (Timespan.heading ~locale:App_shared.Locale.American ~today t);
  Alcotest.(check string) "yesterday" "Friday, November 27, 2026 (yesterday)" (Timespan.heading ~locale:App_shared.Locale.American ~today:(today + 1) t);
  Alcotest.(check string) "older" "Friday, November 27, 2026" (Timespan.heading ~locale:App_shared.Locale.American ~today:(today + 5) t);
  Alcotest.(check (option (float 0.1))) "datetime-local" (Some t) (Timespan.of_local "2026-11-27T09:00");
  Alcotest.(check string) "to local" "2026-11-27T09:00" (Timespan.to_local t)

let test_dotenv () =
  Alcotest.(check (list (pair string string)))
    "parsed"
    [ ("A", "1"); ("B", "two words"); ("C", "x"); ("D", "it's") ]
    (Config.parse_dotenv "# comment\nA=1\n\nB=\"two words\"\nexport C=x # inline\nD='it's'\nnot a pair\n")

let test_config () =
  let file = Filename.temp_file "traggo" ".env" in
  Out_channel.with_open_bin file (fun oc ->
      output_string oc "TRAGGO_PORT=5555\nTRAGGO_PASS_STRENGTH=4\nTRAGGO_DEFAULT_USER_NAME=boss\n");
  (* The environment wins over the file, as godotenv.Load. *)
  Unix.putenv "TRAGGO_PASS_STRENGTH" "12";
  match Config.get ~files:[ file ] () with
  | Error e -> Alcotest.fail e
  | Ok c ->
      Alcotest.(check int) "port from the file" 5555 c.port;
      Alcotest.(check int) "strength from the environment" 12 c.pass_strength;
      Alcotest.(check string) "name" "boss" c.default_user_name;
      Alcotest.(check string) "pass default" "admin" c.default_user_pass;
      Alcotest.(check string) "connection default" "data/traggo.db" c.database_connection;
      Unix.putenv "TRAGGO_DATABASE_DIALECT" "postgres";
      Alcotest.(check bool) "postgres refused" true (Result.is_error (Config.get ~files:[] ()));
      Unix.putenv "TRAGGO_DATABASE_DIALECT" "sqlite3";
      Unix.putenv "TRAGGO_PORT" "asdasd";
      Alcotest.(check bool) "bad port refused" true (Result.is_error (Config.get ~files:[] ()))

(* statistics/summary_test.go, one for one. *)
let test_stats () =
  let open Traggo_core in
  let t s = Option.get (Timemath.parse_rfc3339 s) in
  let big =
    [ ("2019-06-11T10:00:00Z", 10, [ ("proj", "gotify"); ("type", "review"); ("issue", "13") ]);
      ("2019-06-11T10:01:00Z", 60, [ ("proj", "gotify"); ("type", "review"); ("issue", "12") ]);
      ("2019-06-11T10:02:00Z", 7, [ ("proj", "gotify"); ("type", "review"); ("issue", "13") ]);
      ("2019-06-11T10:03:00Z", 14, [ ("proj", "gotify"); ("type", "work"); ("issue", "15") ]);
      ("2019-06-11T10:04:00Z", 16, [ ("proj", "gotify"); ("type", "work"); ("issue", "14") ]);
      ("2019-06-11T10:05:00Z", 33, [ ("proj", "gotify"); ("type", "support"); ("issue", "10") ]);
      ("2019-06-11T10:05:00Z", 12, [ ("proj", "gotify"); ("type", "support"); ("issue", "13") ]);
      ("2019-06-11T10:06:00Z", 90, [ ("type", "break") ]);
      ("2019-06-11T10:08:00Z", 32, [ ("proj", "traggo"); ("type", "work"); ("issue", "10") ]);
      ("2019-06-11T10:09:00Z", 21, [ ("proj", "traggo"); ("type", "work"); ("issue", "15") ]);
      ("2019-06-11T10:10:00Z", 18, [ ("proj", "traggo"); ("type", "work"); ("issue", "12") ]);
      ("2019-06-11T10:11:00Z", 56, [ ("proj", "traggo"); ("type", "review"); ("issue", "11") ]);
      ("2019-06-11T10:12:00Z", 44, [ ("type", "break") ]) ]
  in
  (* multiple 3 has 33 seconds for the traggo issue 10 span; 4 to 6 have 32. *)
  let big3 = List.mapi (fun i (s, d, tags) -> if i = 8 then (s, 33, tags) else (s, d, tags)) big in
  let one = [ ("2019-06-11T10:00:00Z", 10, [ ("type", "review") ]) ] in
  let two = [ ("2019-06-11T10:00:00Z", 10, [ ("type", "review"); ("issue", "13") ]) ] in
  let r a b = (a, b) in
  let quarter = [ r "2019-06-11T10:00:00Z" "2019-06-11T10:15:00Z" ] in
  let cases =
    [ ("simple", one, [ "type" ], [], [], [ r "2019-06-11T10:00:00Z" "2019-06-11T10:00:10Z" ], [ [ ("type", "review", 10) ] ]);
      ("boundaries 1", one, [ "type" ], [], [], [ r "2019-06-11T10:00:00Z" "2019-06-11T10:00:05Z" ], [ [ ("type", "review", 5) ] ]);
      ("boundaries 2", one, [ "type" ], [], [], [ r "2019-06-11T10:00:05Z" "2019-06-11T10:00:10Z" ], [ [ ("type", "review", 5) ] ]);
      ("boundaries 3", one, [ "type" ], [], [], [ r "2019-06-11T10:00:04Z" "2019-06-11T10:00:06Z" ], [ [ ("type", "review", 2) ] ]);
      ("exclude 1", two, [ "type" ], [], [ ("issue", "13") ], [ r "2019-06-11T10:00:04Z" "2019-06-11T10:00:06Z" ], [ [] ]);
      ( "empty range", two, [ "type" ], [], [],
        [ r "2019-06-11T10:00:04Z" "2019-06-11T10:00:06Z"; r "2019-06-12T10:00:04Z" "2019-06-12T10:00:06Z" ],
        [ [ ("type", "review", 2) ]; [ ("type", "review", 0) ] ] );
      ("include 1", two, [ "type" ], [ ("issue", "13") ], [], [ r "2019-06-11T10:00:00Z" "2019-06-11T10:00:10Z" ], [ [ ("type", "review", 10) ] ]);
      ( "multiple 1",
        [ ("2019-06-11T10:00:00Z", 10, [ ("type", "review"); ("issue", "13") ]); ("2019-06-11T10:01:00Z", 10, [ ("type", "review"); ("issue", "14") ]) ],
        [ "type" ], [], [], [ r "2019-06-11T10:00:00Z" "2019-06-11T10:02:00Z" ], [ [ ("type", "review", 20) ] ] );
      ( "multiple 2",
        [ ("2019-06-11T10:00:00Z", 10, [ ("type", "review"); ("issue", "13") ]); ("2019-06-11T10:01:00Z", 10, [ ("type", "review"); ("issue", "14") ]) ],
        [ "type" ], [], [ ("issue", "14") ], [ r "2019-06-11T10:00:00Z" "2019-06-11T10:02:00Z" ], [ [ ("type", "review", 10) ] ] );
      ( "fill empty range", one, [ "type" ], [], [],
        [ r "2019-06-10T09:58:00Z" "2019-06-10T09:59:59Z"; r "2019-06-10T10:00:00Z" "2019-06-11T10:02:00Z" ],
        [ [ ("type", "review", 0) ]; [ ("type", "review", 10) ] ] );
      ( "multiple 3", big3, [ "type" ], [], [], quarter,
        [ [ ("type", "break", 134); ("type", "review", 133); ("type", "support", 45); ("type", "work", 102) ] ] );
      ( "multiple 4", big, [ "type"; "issue" ], [], [], quarter,
        [ [ ("issue", "10", 65); ("issue", "11", 56); ("issue", "12", 78); ("issue", "13", 29); ("issue", "14", 16); ("issue", "15", 35);
            ("type", "break", 134); ("type", "review", 133); ("type", "support", 45); ("type", "work", 101) ] ] );
      ( "multiple 5", big, [ "type" ], [ ("issue", "13"); ("issue", "12") ], [], quarter,
        [ [ ("type", "review", 77); ("type", "support", 12); ("type", "work", 18) ] ] );
      ( "multiple 6", big, [ "type" ], [], [ ("issue", "10"); ("issue", "11"); ("issue", "14"); ("issue", "15") ], quarter,
        [ [ ("type", "break", 134); ("type", "review", 77); ("type", "support", 12); ("type", "work", 18) ] ] ) ]
  in
  List.iter
    (fun (name, spans, keys, include_, exclude, ranges, expected) ->
      run (Db.connect (temp_db ()));
      let u = run (Db.create_user ~name:"stats" ~pass:"" ~admin:false) in
      List.iteri
        (fun i (start, secs, tags) ->
          let a = t start in
          let b = Timemath.add Timemath.Second a secs in
          exec
            (Printf.sprintf "INSERT INTO time_spans (id, start_utc, end_utc, start_user_time, end_user_time, offset_utc, user_id, note) VALUES (%d, '%s', '%s', '%s', '%s', 0, %d, '')"
               (i + 1) (Timemath.to_sql a) (Timemath.to_sql b) (Timemath.to_sql a) (Timemath.to_sql b) u.id);
          List.iter (fun (k, v) -> exec (Printf.sprintf "INSERT INTO time_span_tags VALUES (%d, '%s', '%s')" (i + 1) k v)) tags)
        spans;
      let ranges = List.map (fun (a, b) -> (t a, t b)) ranges in
      match run (Db.stats ~user_id:u.id ~ranges ~keys ~include_ ~exclude) with
      | Error e -> Alcotest.fail (name ^ ": " ^ e)
      | Ok got ->
          Alcotest.(check (list (pair string string))) (name ^ " ranges")
            (List.map (fun (a, b) -> (Timemath.to_rfc3339 a, Timemath.to_rfc3339 b)) ranges)
            (List.map (fun (a, b, _) -> (Timemath.to_rfc3339 a, Timemath.to_rfc3339 b)) got);
          Alcotest.(check (list (list (triple string string int)))) name expected
            (List.map (fun (_, _, l) -> List.map (fun (s : Db.stat) -> (s.key, s.value, int_of_float s.seconds)) l) got))
    cases;
  match run (Db.stats ~user_id:1 ~ranges:[ (t "2019-06-11T10:00:00Z", t "2019-06-11T09:00:00Z") ] ~keys:[ "type" ] ~include_:[] ~exclude:[]) with
  | Error e -> Alcotest.(check string) "fails" "range start must be before range end" e
  | Ok _ -> Alcotest.fail "start after end accepted"

(* dashboard_test.go, dbrange/ranges_test.go and entry/entries_test.go: the
   ownership checks, validations and messages. *)
let test_dashboards () =
  let open Traggo_core in
  let open Model.Dash in
  run (Db.connect (temp_db ()));
  let u1 = (run (Db.create_user ~name:"d1" ~pass:"" ~admin:false)).id in
  let u2 = (run (Db.create_user ~name:"d2" ~pass:"" ~admin:false)).id in
  let err name expected r = match r with Error e -> Alcotest.(check string) name expected e | Ok _ -> Alcotest.fail (name ^ ": accepted") in
  let ok = function Ok x -> x | Error e -> Alcotest.fail e in
  Alcotest.(check int) "none" 0 (List.length (run (Db.dashboards u1)));
  let d = run (Db.create_dashboard ~user_id:u1 ~name:"cool dashboard") in
  Alcotest.(check (list string)) "created" [ "cool dashboard" ] (List.map (fun (x : dashboard) -> x.name) (run (Db.dashboards u1)));
  Alcotest.(check int) "not the other user's" 0 (List.length (run (Db.dashboards u2)));
  err "update other" "dashboard does not exist" (run (Db.update_dashboard ~user_id:u2 ~id:d ~name:"kek"));
  err "update missing" "dashboard does not exist" (run (Db.update_dashboard ~user_id:u1 ~id:55 ~name:"kek"));
  ok (run (Db.update_dashboard ~user_id:u1 ~id:d ~name:"kek"));
  Alcotest.(check (list string)) "renamed" [ "kek" ] (List.map (fun (x : dashboard) -> x.name) (run (Db.dashboards u1)));
  (* ranges *)
  let rng ?(id = 0) ?(editable = false) from to_ = { id; name = "new range"; editable; from; to_ } in
  err "range from" "range from (now-1) invalid: expected unit at the end but got nothing" (run (Db.add_range ~user_id:u1 ~dashboard_id:d (rng "now-1" "now")));
  err "range to" "range to (now-2) invalid: expected unit at the end but got nothing" (run (Db.add_range ~user_id:u1 ~dashboard_id:d (rng "now" "now-2")));
  err "range other" "dashboard does not exist" (run (Db.add_range ~user_id:u2 ~dashboard_id:d (rng "now-1d" "now")));
  let r = ok (run (Db.add_range ~user_id:u1 ~dashboard_id:d (rng "now-1d" "now-2d"))) in
  err "update range other" "dashboard does not exist" (run (Db.update_range ~user_id:u2 (rng ~id:r "now-1d" "now")));
  err "update range missing" "dashboard range does not exist" (run (Db.update_range ~user_id:u1 (rng ~id:99 "now-1d" "now")));
  ok (run (Db.update_range ~user_id:u1 (rng ~id:r ~editable:true "now/w" "now/w")));
  (* entries *)
  let pos = { w = 2; h = 1; x = 1; y = 3 } and zero = { w = 0; h = 0; x = 0; y = 0 } in
  let e ?(id = 0) ?(keys = [ "abc" ]) ?(range = Range ("now-2d", "now-5d")) ?(exclude = []) ?(include_ = []) title =
    { id; title; total = false; chart = Bar_chart; keys; interval = Timemath.Daily; range; exclude; include_; mobile = zero; desktop = pos }
  in
  err "entry missing dashboard" "dashboard does not exist" (run (Db.add_entry ~user_id:u1 ~dashboard_id:5 (e "test")));
  err "entry missing range" "dashboard range does not exist" (run (Db.add_entry ~user_id:u1 ~dashboard_id:d (e ~range:(Range_id 55) "test")));
  err "entry other" "dashboard does not exist" (run (Db.add_entry ~user_id:u2 ~dashboard_id:d (e "test")));
  err "entry to" "range to (now-2) invalid: expected unit at the end but got nothing" (run (Db.add_entry ~user_id:u1 ~dashboard_id:d (e ~range:(Range ("now-2d", "now-2")) "test")));
  err "entry from" "range from (now-2) invalid: expected unit at the end but got nothing" (run (Db.add_entry ~user_id:u1 ~dashboard_id:d (e ~range:(Range ("now-2", "now-2d")) "test")));
  err "no tags" "at least one tag is required" (run (Db.add_entry ~user_id:u1 ~dashboard_id:d (e ~keys:[] "test")));
  err "duplicate" "exclude tags: tag 'a:b' is present multiple times" (run (Db.add_entry ~user_id:u1 ~dashboard_id:d (e ~exclude:[ ("a", "b"); ("a", "b") ] "test")));
  err "both" "tag 'a:b' is present in both exclude tags and include tags" (run (Db.add_entry ~user_id:u1 ~dashboard_id:d (e ~exclude:[ ("a", "b") ] ~include_:[ ("a", "b") ] "test")));
  let e1 = ok (run (Db.add_entry ~user_id:u1 ~dashboard_id:d (e ~exclude:[ ("x", "1") ] ~include_:[ ("y", "2") ] "test"))) in
  let _ = ok (run (Db.add_entry ~user_id:u1 ~dashboard_id:d (e ~range:(Range_id r) "other"))) in
  err "range used" "range is used in entries: other" (run (Db.remove_range ~user_id:u1 r));
  let got = Option.get (run (Db.dashboard ~user_id:u1 d)) in
  (match got.entries with
  | [ a; b ] ->
      Alcotest.(check bool) "desktop enhanced" true (a.desktop = { w = 2; h = 3; x = 1; y = 3 });
      Alcotest.(check bool) "mobile enhanced" true (a.mobile = { w = 1; h = 2; x = 0; y = 0 });
      Alcotest.(check bool) "filters" true (a.exclude = [ ("x", "1") ] && a.include_ = [ ("y", "2") ]);
      Alcotest.(check bool) "own range" true (a.range = Range ("now-2d", "now-5d"));
      Alcotest.(check bool) "named range" true (b.range = Range_id r)
  | _ -> Alcotest.fail "two entries");
  Alcotest.(check bool) "range editable" true ((List.hd got.ranges).editable);
  err "update entry other" "dashboard does not exist" (run (Db.update_entry ~user_id:u2 (e ~id:e1 "x")));
  err "update entry missing" "entry does not exist" (run (Db.update_entry ~user_id:u1 (e ~id:3 "x")));
  err "update entry from" "range from (now-2) invalid: expected unit at the end but got nothing" (run (Db.update_entry ~user_id:u1 (e ~id:e1 ~range:(Range ("now-2", "now-5d")) "x")));
  ok (run (Db.update_entry ~user_id:u1 { (e ~id:e1 ~keys:[ "kek" ] ~range:(Range ("now-2d", "now-12d")) "cool title") with chart = Pie_chart }));
  let a = List.hd (Option.get (run (Db.dashboard ~user_id:u1 d))).entries in
  Alcotest.(check bool) "updated" true (a.title = "cool title" && a.keys = [ "kek" ] && a.chart = Pie_chart && a.exclude = [] && a.include_ = []);
  (* gorm's JSON of a position. *)
  let q = (Caqti_type.int ->! Caqti_type.string) "SELECT desktop_position FROM dashboard_entries WHERE id = ?" in
  Alcotest.(check string) "position json" {|{"Version":"v1","w":2,"h":1,"x":1,"y":3}|}
    (run (Db.use (fun (module C : Caqti_lwt.CONNECTION) -> C.find q e1)));
  err "remove entry other" "dashboard does not exist" (run (Db.remove_entry ~user_id:u2 e1));
  ok (run (Db.remove_entry ~user_id:u1 e1));
  (* dashboard_test.go's TestDeleteDashboard: the other user's stays. *)
  let d2 = run (Db.create_dashboard ~user_id:u2 ~name:"test") in
  let _ = ok (run (Db.add_range ~user_id:u2 ~dashboard_id:d2 (rng "now-1d" "now"))) in
  let _ = ok (run (Db.add_entry ~user_id:u2 ~dashboard_id:d2 (e "e"))) in
  err "remove other" "dashboard does not exist" (run (Db.remove_dashboard ~user_id:u2 d));
  ok (run (Db.remove_dashboard ~user_id:u1 d));
  Alcotest.(check int) "removed" 0 (List.length (run (Db.dashboards u1)));
  let count t = run (Db.use (fun (module C : Caqti_lwt.CONNECTION) -> C.find ((Caqti_type.unit ->! Caqti_type.int) ("SELECT COUNT(*) FROM " ^ t)) ())) in
  Alcotest.(check (list int)) "cascade" [ 1; 1; 1; 0 ] (List.map count [ "dashboards"; "dashboard_ranges"; "dashboard_entries"; "dashboard_tag_filters" ])

let () =
  Alcotest.run "core"
    [
      ("db", [ Alcotest.test_case "schema" `Quick test_schema; Alcotest.test_case "default user" `Quick test_default_user;
          Alcotest.test_case "devices" `Quick test_devices;
          Alcotest.test_case "device expiry" `Quick test_expiry;
          Alcotest.test_case "user delete" `Quick test_user_delete;
          Alcotest.test_case "tags" `Quick test_tags;
          Alcotest.test_case "time spans" `Quick test_spans;
          Alcotest.test_case "settings" `Quick test_settings ]);
      ("time", [ Alcotest.test_case "parse range" `Quick test_parse_range ]);
      ("statistics", [ Alcotest.test_case "stats" `Quick test_stats ]);
      ("dashboards", [ Alcotest.test_case "crud" `Quick test_dashboards ]);
      ("locale", [ Alcotest.test_case "moment formats and input" `Quick test_locale ]);
      ("time span text", [ Alcotest.test_case "tags, durations, headings" `Quick test_timespan_text ]);
      ("color", [ Alcotest.test_case "chip, picker and events" `Quick test_color ]);
      ("calendar", [ Alcotest.test_case "views, segments, content" `Quick test_calendar ]);
      ("relative time", [ Alcotest.test_case "fromNow" `Quick test_relative_time ]);
      ("sqltime", [ Alcotest.test_case "go-sqlite3" `Quick test_sqltime ]);
      ("password", [ Alcotest.test_case "bcrypt" `Quick test_password ]);
      ("config", [ Alcotest.test_case "dotenv" `Quick test_dotenv; Alcotest.test_case "env" `Quick test_config ]);
    ]
