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
let test_relative_time () =
  let ago s = Relative_time.ago ~now:1e9 (1e9 -. s) in
  List.iter
    (fun (s, expected) -> Alcotest.(check string) (string_of_float s) expected (ago s))
    [
      (10., "a few seconds ago"); (44., "a few seconds ago"); (45., "a minute ago"); (89., "a minute ago");
      (90., "2 minutes ago"); (44. *. 60., "44 minutes ago"); (45. *. 60., "an hour ago"); (90. *. 60., "2 hours ago");
      (21. *. 3600., "21 hours ago"); (22. *. 3600., "a day ago"); (36. *. 3600., "2 days ago"); (25. *. 86400., "25 days ago");
      (26. *. 86400., "a month ago"); (60. *. 86400., "2 months ago"); (400. *. 86400., "a year ago");
      (800. *. 86400., "2 years ago");
    ];
  Alcotest.(check string) "future" "in an hour" (Relative_time.ago ~now:0. 3600.)

(* user/remove.go: deleting a user deletes its devices, by the foreign keys. *)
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

let exec sql = run (Db.use (fun (module C : Caqti_lwt.CONNECTION) -> C.exec ((Caqti_type.unit ->. Caqti_type.unit) sql) ()))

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
  Alcotest.(check string) "header" "27 Fri" (column_header (date "2026-11-27"));
  Alcotest.(check string) "header pads" "01 Tue" (column_header (date "2026-12-01"));
  Alcotest.(check (list string)) "LT" [ "12:00 AM"; "9:00 AM"; "12:00 PM"; "1:05 PM" ] (List.map lt [ 0.; 32400.; 43200.; 47100. ]);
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
  Alcotest.(check string) "date line" "2:00 PM - 4:30 PM" (date_line ~start:50400. ~end_:59400. ~has_end:true);
  Alcotest.(check string) "timer line" "8:00 PM - now" (date_line ~start:72000. ~end_:84540. ~has_end:false);
  Alcotest.(check (list (pair int int))) "lanes"
    [ (0, 2); (1, 2); (0, 2); (0, 1); (0, 2); (1, 2) ]
    (lanes [ (0., 10.); (5., 15.); (12., 20.); (30., 40.); (50., 50.); (50., 60.) ]);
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
  Alcotest.(check string) "today" "Friday, November 27, 2026 (today)" (Timespan.heading ~today t);
  Alcotest.(check string) "yesterday" "Friday, November 27, 2026 (yesterday)" (Timespan.heading ~today:(today + 1) t);
  Alcotest.(check string) "older" "Friday, November 27, 2026" (Timespan.heading ~today:(today + 5) t);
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

let () =
  Alcotest.run "core"
    [
      ("db", [ Alcotest.test_case "schema" `Quick test_schema; Alcotest.test_case "default user" `Quick test_default_user;
          Alcotest.test_case "devices" `Quick test_devices;
          Alcotest.test_case "device expiry" `Quick test_expiry;
          Alcotest.test_case "user delete" `Quick test_user_delete;
          Alcotest.test_case "tags" `Quick test_tags;
          Alcotest.test_case "time spans" `Quick test_spans ]);
      ("time span text", [ Alcotest.test_case "tags, durations, headings" `Quick test_timespan_text ]);
      ("color", [ Alcotest.test_case "chip, picker and events" `Quick test_color ]);
      ("calendar", [ Alcotest.test_case "views, segments, content" `Quick test_calendar ]);
      ("relative time", [ Alcotest.test_case "fromNow" `Quick test_relative_time ]);
      ("sqltime", [ Alcotest.test_case "go-sqlite3" `Quick test_sqltime ]);
      ("password", [ Alcotest.test_case "bcrypt" `Quick test_password ]);
      ("config", [ Alcotest.test_case "dotenv" `Quick test_dotenv; Alcotest.test_case "env" `Quick test_config ]);
    ]
