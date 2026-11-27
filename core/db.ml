(* SQLite through Caqti on Lwt, with Traggo v0.8.3's tables: the schema is
   the DDL gorm's AutoMigrate writes for SQLite (database/database.go), so a
   traggo.db opens here unchanged and a database made here opens in Traggo.
   SQLite stores each statement without its IF NOT EXISTS, so the schema in
   sqlite_master is the same as gorm's. *)

open Caqti_request.Infix

module T = struct
  include Caqti_type.Std

  let user =
    product (fun id name pass admin : Model.user -> { id; name; pass; admin })
    @@ proj int (fun (u : Model.user) -> u.id)
    @@ proj string (fun (u : Model.user) -> u.name)
    @@ proj octets (fun (u : Model.user) -> u.pass)
    @@ proj bool (fun (u : Model.user) -> u.admin)
    @@ proj_end
end

(* In the order of model.All(), as gorm creates them. *)
let schema =
  [
    {|CREATE TABLE IF NOT EXISTS "tag_definitions" ("key" varchar(255),"user_id" int REFERENCES users(id) ON DELETE CASCADE,"color" varchar(255) )|};
    {|CREATE TABLE IF NOT EXISTS "users" ("id" integer primary key autoincrement,"name" varchar(255) UNIQUE,"pass" blob,"admin" bool )|};
    {|CREATE UNIQUE INDEX IF NOT EXISTS uix_users_id ON "users"("id") |};
    {|CREATE TABLE IF NOT EXISTS "devices" ("id" integer primary key autoincrement,"token" varchar(255) UNIQUE,"name" varchar(255),"user_id" int REFERENCES users(id) ON DELETE CASCADE,"created_at" datetime,"type" varchar(255),"active_at" datetime )|};
    {|CREATE UNIQUE INDEX IF NOT EXISTS uix_devices_id ON "devices"("id") |};
    {|CREATE TABLE IF NOT EXISTS "time_spans" ("id" integer primary key autoincrement,"start_utc" datetime,"end_utc" datetime,"start_user_time" datetime,"end_user_time" datetime,"offset_utc" integer,"user_id" int REFERENCES users(id) ON DELETE CASCADE,"note" varchar(255) )|};
    {|CREATE UNIQUE INDEX IF NOT EXISTS uix_time_spans_id ON "time_spans"("id") |};
    {|CREATE TABLE IF NOT EXISTS "time_span_tags" ("time_span_id" int REFERENCES time_spans(id) ON DELETE CASCADE,"key" varchar(255),"string_value" varchar(255) )|};
    {|CREATE TABLE IF NOT EXISTS "user_settings" ("user_id" integer primary key autoincrement,"theme" varchar(255),"date_locale" varchar(255),"first_day_of_the_week" varchar(255),"date_time_input_style" varchar(255) )|};
    {|CREATE UNIQUE INDEX IF NOT EXISTS uix_user_settings_user_id ON "user_settings"(user_id) |};
    {|CREATE TABLE IF NOT EXISTS "dashboards" ("id" integer primary key autoincrement,"user_id" int REFERENCES users(id) ON DELETE CASCADE,"name" varchar(255) )|};
    {|CREATE UNIQUE INDEX IF NOT EXISTS uix_dashboards_id ON "dashboards"("id") |};
    {|CREATE TABLE IF NOT EXISTS "dashboard_entries" ("id" integer primary key autoincrement,"dashboard_id" int REFERENCES dashboards(id) ON DELETE CASCADE,"title" varchar(255),"total" bool DEFAULT false,"type" varchar(255),"keys" varchar(255),"interval" varchar(255),"range_id" integer,"range_from" varchar(255),"range_to" varchar(255),"mobile_position" varchar(255),"desktop_position" varchar(255) )|};
    {|CREATE UNIQUE INDEX IF NOT EXISTS uix_dashboard_entries_id ON "dashboard_entries"("id") |};
    {|CREATE TABLE IF NOT EXISTS "dashboard_tag_filters" ("dashboard_entry_id" int REFERENCES dashboard_entries(id) ON DELETE CASCADE,"key" varchar(255),"string_value" varchar(255),"include" bool )|};
    {|CREATE TABLE IF NOT EXISTS "dashboard_ranges" ("id" integer primary key autoincrement,"name" varchar(255),"dashboard_id" int REFERENCES dashboards(id) ON DELETE CASCADE,"editable" bool,"from" varchar(255),"to" varchar(255) )|};
    {|CREATE UNIQUE INDEX IF NOT EXISTS uix_dashboard_ranges_id ON "dashboard_ranges"("id") |};
  ]

type pool = (Caqti_lwt.connection, Caqti_error.t) Caqti_lwt_unix.Pool.t

let pool : pool option ref = ref None

let use f =
  match !pool with
  | None -> Lwt.fail_with "Db.use: not connected"
  | Some p ->
      Lwt.bind (Caqti_lwt_unix.Pool.use f p) (function
        | Ok v -> Lwt.return v
        | Error e -> Lwt.fail_with (Caqti_error.show e))

let foreign_keys = (T.unit ->. T.unit) "PRAGMA foreign_keys = ON"

(* Traggo creates the directory of the database file (createDirectoryIfSqlite). *)
let rec mkdir_p dir =
  if not (Sys.file_exists dir) then begin
    mkdir_p (Filename.dirname dir);
    try Sys.mkdir dir 0o777 with Sys_error _ when Sys.file_exists dir -> ()
  end

(** Opens the database at [path], creating its directory and the missing
    tables. One connection, as Traggo's SetMaxOpenConns(1) for sqlite3. *)
let connect path =
  mkdir_p (Filename.dirname path);
  let uri = Uri.make ~scheme:"sqlite3" ~path () in
  let post_connect (module C : Caqti_lwt.CONNECTION) = C.exec foreign_keys () in
  match Caqti_lwt_unix.connect_pool ~pool_config:(Caqti_pool_config.create ~max_size:1 ()) ~post_connect uri with
  | Error e -> Lwt.fail_with (Caqti_error.show e)
  | Ok p ->
      pool := Some p;
      Lwt_list.iter_s
        (fun sql -> use (fun (module C : Caqti_lwt.CONNECTION) -> C.exec ((T.unit ->. T.unit) sql) ()))
        schema

(* Users *)

let q_count_users = (T.unit ->! T.int) "SELECT COUNT(*) FROM users"
let q_user_by_name = (T.string ->? T.user) "SELECT id, name, pass, admin FROM users WHERE name = ?"
let q_user_by_id = (T.int ->? T.user) "SELECT id, name, pass, admin FROM users WHERE id = ?"

let q_insert_user =
  (T.(t3 string octets bool) ->! T.int) "INSERT INTO users (name, pass, admin) VALUES (?, ?, ?) RETURNING id"

let count_users () = use (fun (module C : Caqti_lwt.CONNECTION) -> C.find q_count_users ())
let user_by_name name = use (fun (module C : Caqti_lwt.CONNECTION) -> C.find_opt q_user_by_name name)
let user_by_id id = use (fun (module C : Caqti_lwt.CONNECTION) -> C.find_opt q_user_by_id id)

let create_user ~name ~pass ~admin : Model.user Lwt.t =
  Lwt.map
    (fun id -> { Model.id; name; pass; admin })
    (use (fun (module C : Caqti_lwt.CONNECTION) -> C.find q_insert_user (name, pass, admin)))

(** Creates the admin user when there is no user, as Traggo's initDatabase;
    true when it did. *)
let create_default_user ~name ~pass ~strength =
  Lwt.bind (count_users ()) (function
    | 0 -> Lwt.map (fun _ -> true) (create_user ~name ~pass:(Password.create ~strength pass) ~admin:true)
    | _ -> Lwt.return false)

(* Devices *)

module D = struct
  let time =
    Caqti_type.(custom ~encode:(fun t -> Ok (Sqltime.to_string t)) ~decode:(fun s ->
        match Sqltime.of_string s with Some t -> Ok t | None -> Error ("not a datetime: " ^ s)) string)

  let device_type =
    Caqti_type.(custom ~encode:(fun t -> Ok (Model.device_type_to_string t)) ~decode:(fun s ->
        match Model.device_type_of_string s with Some t -> Ok t | None -> Error ("unknown device type: " ^ s)) string)

  let device =
    let open Caqti_type in
    product (fun id token name user_id created_at type_ active_at : Model.device ->
        { id; token; name; user_id; created_at; type_; active_at })
    @@ proj int (fun (d : Model.device) -> d.id)
    @@ proj string (fun (d : Model.device) -> d.token)
    @@ proj string (fun (d : Model.device) -> d.name)
    @@ proj int (fun (d : Model.device) -> d.user_id)
    @@ proj time (fun (d : Model.device) -> d.created_at)
    @@ proj device_type (fun (d : Model.device) -> d.type_)
    @@ proj time (fun (d : Model.device) -> d.active_at)
    @@ proj_end
end

let device_cols = "id, token, name, user_id, created_at, type, active_at"
let q_device_by_token = (T.string ->? D.device) ("SELECT " ^ device_cols ^ " FROM devices WHERE token = ?")

let q_insert_device =
  (T.(t6 string string int D.time D.device_type D.time) ->! T.int)
    "INSERT INTO devices (token, name, user_id, created_at, type, active_at) VALUES (?, ?, ?, ?, ?, ?) RETURNING id"

let q_delete_device = (T.int ->. T.unit) "DELETE FROM devices WHERE id = ?"

let device_by_token token = use (fun (module C : Caqti_lwt.CONNECTION) -> C.find_opt q_device_by_token token)
let delete_device id = use (fun (module C : Caqti_lwt.CONNECTION) -> C.exec q_delete_device id)

(* auth/rand: 20 characters of [a-zA-Z0-9], each a random byte modulo 62. *)
let chars = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"
let random_token () = String.map (fun c -> chars.[Char.code c mod 62]) (Mirage_crypto_rng.generate 20)

(** A new device of the user, with a token no other device has, as
    device/create.go's createDeviceInternal. *)
let create_device ~user_id ~name ~type_ : Model.device Lwt.t =
  let rec fresh () =
    let token = random_token () in
    Lwt.bind (device_by_token token) (function None -> Lwt.return token | Some _ -> fresh ())
  in
  Lwt.bind (fresh ()) (fun token ->
      let now = Unix.gettimeofday () in
      Lwt.map
        (fun id -> { Model.id; token; name; user_id; created_at = now; type_; active_at = now })
        (use (fun (module C : Caqti_lwt.CONNECTION) -> C.find q_insert_device (token, name, user_id, now, type_, now))))

let q_device_by_id = (T.int ->? D.device) ("SELECT " ^ device_cols ^ " FROM devices WHERE id = ?")

(* device/get.go: newest activity first. active_at is text, ordered as Traggo's. *)
let q_devices_of_user =
  (T.int ->* D.device) ("SELECT " ^ device_cols ^ " FROM devices WHERE user_id = ? ORDER BY active_at DESC")

let q_update_device = (T.(t3 string D.device_type int) ->. T.unit) "UPDATE devices SET name = ?, type = ? WHERE id = ?"
let q_touch_device = (T.(t2 D.time int) ->. T.unit) "UPDATE devices SET active_at = ? WHERE id = ?"

let q_expiring_devices =
  (T.unit ->* D.device) ("SELECT " ^ device_cols ^ " FROM devices WHERE type IN ('ShortExpiry', 'LongExpiry')")

let device_by_id id = use (fun (module C : Caqti_lwt.CONNECTION) -> C.find_opt q_device_by_id id)
let devices_of_user user_id = use (fun (module C : Caqti_lwt.CONNECTION) -> C.collect_list q_devices_of_user user_id)

let update_device (d : Model.device) =
  use (fun (module C : Caqti_lwt.CONNECTION) -> C.exec q_update_device (d.name, d.type_, d.id))

let touch_device id ~now = use (fun (module C : Caqti_lwt.CONNECTION) -> C.exec q_touch_device (now, id))

(** auth/cleanup.go: deletes the expired devices; gives how many. The times
    are compared as times, not as text, so rows Traggo wrote with another
    zone offset are read right. *)
let delete_expired ~now =
  Lwt.bind (use (fun (module C : Caqti_lwt.CONNECTION) -> C.collect_list q_expiring_devices ())) (fun ds ->
      let expired = List.filter (Model.device_expired ~now) ds in
      Lwt.map (fun () -> List.length expired) (Lwt_list.iter_s (fun (d : Model.device) -> delete_device d.id) expired))

(* Users, for the admin (user/*.go) *)

(* user/get.go: gorm's Find, in the table's order. *)
let q_users = (T.unit ->* T.user) "SELECT id, name, pass, admin FROM users ORDER BY id"
let q_update_user = (T.(t4 string octets bool int) ->. T.unit) "UPDATE users SET name = ?, pass = ?, admin = ? WHERE id = ?"
let q_delete_user = (T.int ->. T.unit) "DELETE FROM users WHERE id = ?"

let users () = use (fun (module C : Caqti_lwt.CONNECTION) -> C.collect_list q_users ())

let update_user (u : Model.user) =
  use (fun (module C : Caqti_lwt.CONNECTION) -> C.exec q_update_user (u.name, u.pass, u.admin, u.id))

(** Deletes the user; the foreign keys delete its devices, time spans,
    tags and dashboards, as Traggo's. *)
let delete_user id = use (fun (module C : Caqti_lwt.CONNECTION) -> C.exec q_delete_user id)

(* Tag definitions (tag/*.go) *)

module G = struct
  let tag =
    let open Caqti_type in
    product (fun key color usages : Model.tag -> { key; color; usages })
    @@ proj string (fun (t : Model.tag) -> t.key)
    @@ proj string (fun (t : Model.tag) -> t.color)
    @@ proj int (fun (t : Model.tag) -> t.usages)
    @@ proj_end
end

let spans_of_user = "SELECT id FROM time_spans WHERE user_id = ?"

(* tag/get.go: the usages are a count of time_span_tags, most used first. *)
let q_tags_of_user =
  (T.(t2 int int) ->* G.tag)
    ("SELECT key, color, (SELECT COUNT(*) FROM time_span_tags WHERE time_span_id IN (" ^ spans_of_user
   ^ ") AND time_span_tags.key = tag_definitions.key) AS usages FROM tag_definitions WHERE user_id = ? ORDER BY usages DESC")

let q_tag_by_key =
  (T.(t2 int string) ->? G.tag) "SELECT key, color, 0 FROM tag_definitions WHERE user_id = ? AND key = ?"

let q_insert_tag = (T.(t3 string int string) ->. T.unit) "INSERT INTO tag_definitions (key, user_id, color) VALUES (?, ?, ?)"

let q_update_tag =
  (T.(t4 string string int string) ->. T.unit) "UPDATE tag_definitions SET key = ?, color = ? WHERE user_id = ? AND key = ?"

let q_rename_span_tags =
  (T.(t3 string int string) ->. T.unit)
    ("UPDATE time_span_tags SET key = ? WHERE time_span_id IN (" ^ spans_of_user ^ ") AND key = ?")

let q_delete_span_tags =
  (T.(t2 int string) ->. T.unit) ("DELETE FROM time_span_tags WHERE time_span_id IN (" ^ spans_of_user ^ ") AND key = ?")

let q_delete_tag = (T.(t2 int string) ->. T.unit) "DELETE FROM tag_definitions WHERE user_id = ? AND key = ?"

(* The dashboard entries whose keys may name the tag: Traggo's three LIKEs,
   which also match a key that contains it. *)
let q_entries_using =
  (T.(t4 int string string string) ->* T.(t4 int string string string))
    "SELECT dashboard_entries.id, dashboard_entries.keys, dashboards.name, dashboard_entries.title FROM dashboard_entries INNER JOIN dashboards ON dashboard_entries.dashboard_id = dashboards.id WHERE dashboards.user_id = ? AND (keys LIKE ? OR keys LIKE ? OR keys LIKE ?)"

let q_set_entry_keys = (T.(t2 string int) ->. T.unit) "UPDATE dashboard_entries SET keys = ? WHERE id = ?"

let entries_using (module C : Caqti_lwt.CONNECTION) ~user_id key =
  C.collect_list q_entries_using (user_id, "%" ^ key, "%" ^ key ^ "%", key ^ "%")

let tags_of_user user_id = use (fun (module C : Caqti_lwt.CONNECTION) -> C.collect_list q_tags_of_user (user_id, user_id))
let tag_by_key ~user_id key = use (fun (module C : Caqti_lwt.CONNECTION) -> C.find_opt q_tag_by_key (user_id, key))

(** tag/create.go; the key is stored in lower case. *)
let create_tag ~user_id ~key ~color : (Model.tag, string) result Lwt.t =
  let key = String.lowercase_ascii key in
  if String.trim key = "" then Lwt.return (Error "tag must not be empty")
  else if String.contains key ' ' then Lwt.return (Error "tag must not contain spaces")
  else
    Lwt.bind (tag_by_key ~user_id key) (function
      | Some _ -> Lwt.return (Error (Printf.sprintf "tag with key '%s' does already exist" key))
      | None ->
          Lwt.map (fun () -> Ok { Model.key; color; usages = 0 })
            (use (fun (module C : Caqti_lwt.CONNECTION) -> C.exec q_insert_tag (key, user_id, color))))

let ( let*? ) = Lwt_result.bind

(** tag/update.go: a new key renames the tag in the user's time spans and in
    the keys of their dashboard entries. As Traggo, the key is stored in
    lower case. Traggo lets a rename take an empty key or one that exists;
    those are refused here. *)
let update_tag ~user_id ~key ~new_key ~color : (unit, string) result Lwt.t =
  let new_key = String.lowercase_ascii new_key in
  Lwt.bind (tag_by_key ~user_id key) (function
    | None -> Lwt.return (Error (Printf.sprintf "tag with key '%s' does not exist" key))
    | Some _ when new_key <> String.lowercase_ascii key && String.contains new_key ' ' ->
        Lwt.return (Error "tag must not contain spaces")
    | Some _ when String.trim new_key = "" -> Lwt.return (Error "tag must not be empty")
    | Some _ ->
        Lwt.bind (if new_key = String.lowercase_ascii key then Lwt.return None else tag_by_key ~user_id new_key) (function
          | Some _ -> Lwt.return (Error (Printf.sprintf "tag with key '%s' does already exist" new_key))
          | None ->
              Lwt.map Result.ok
                (use (fun (module C : Caqti_lwt.CONNECTION) ->
                     C.with_transaction (fun () ->
                         let*? () =
                           if new_key = key then Lwt_result.return ()
                           else
                             let*? () = C.exec q_rename_span_tags (new_key, user_id, key) in
                             let*? entries = entries_using (module C) ~user_id key in
                             Lwt_list.fold_left_s
                               (fun acc (id, keys, _, _) ->
                                 match acc with
                                 | Error _ -> Lwt.return acc
                                 | Ok () ->
                                     let keys = String.split_on_char ',' keys |> List.map (fun k -> if k = key then new_key else k) in
                                     C.exec q_set_entry_keys (String.concat "," keys, id))
                               (Ok ()) entries
                         in
                         C.exec q_update_tag (new_key, color, user_id, key))))))

(** tag/remove.go: refused while a dashboard entry uses the tag; else the
    definition and the tags of the user's time spans with this key go. *)
let delete_tag ~user_id key : (unit, string) result Lwt.t =
  Lwt.bind (tag_by_key ~user_id key) (function
    | None -> Lwt.return (Error (Printf.sprintf "tag with key '%s' does not exist" key))
    | Some _ ->
        use (fun (module C : Caqti_lwt.CONNECTION) ->
            Lwt.bind (entries_using (module C) ~user_id key) (function
              | Error e -> Lwt.return (Error e)
              | Ok ((_, _, dashboard, title) :: _) ->
                  Lwt.return
                    (Ok
                       (Error
                          (Printf.sprintf
                             "tag '%s' is used in dashboard '%s' entry '%s', remove this reference before deleting the tag" key
                             dashboard title)))
              | Ok [] ->
                  Lwt_result.map Result.ok
                    (C.with_transaction (fun () ->
                         let*? () = C.exec q_delete_tag (user_id, key) in
                         C.exec q_delete_span_tags (user_id, key))))))

(* Time spans (timespan/*.go) *)

module S = struct
  let opt_time = Caqti_type.option D.time

  let row =
    let open Caqti_type in
    product (fun id start_utc end_utc start_user end_user offset note -> (id, start_utc, end_utc, start_user, end_user, offset, note))
    @@ proj int (fun (a, _, _, _, _, _, _) -> a)
    @@ proj D.time (fun (_, b, _, _, _, _, _) -> b)
    @@ proj opt_time (fun (_, _, c, _, _, _, _) -> c)
    @@ proj D.time (fun (_, _, _, d, _, _, _) -> d)
    @@ proj opt_time (fun (_, _, _, _, e, _, _) -> e)
    @@ proj int (fun (_, _, _, _, _, f, _) -> f)
    @@ proj string (fun (_, _, _, _, _, _, g) -> g)
    @@ proj_end
end

let span_cols = "id, start_utc, end_utc, start_user_time, end_user_time, offset_utc, COALESCE(note, '')"

let q_timers =
  (T.int ->* S.row)
    ("SELECT " ^ span_cols ^ " FROM time_spans WHERE user_id = ? AND end_user_time IS NULL ORDER BY start_user_time DESC")

(* timespan/get.go: done spans, newest start first, a page at an offset. *)
let q_done_spans =
  (T.(t3 int int int) ->* S.row)
    ("SELECT " ^ span_cols
   ^ " FROM time_spans WHERE user_id = ? AND end_user_time IS NOT NULL ORDER BY start_user_time DESC, id DESC LIMIT ? OFFSET ?")

(* The spans that overlap a wall-clock range, for the calendar. *)
let q_spans_between =
  (T.(t3 int D.time D.time) ->* S.row)
    ("SELECT " ^ span_cols
   ^ " FROM time_spans WHERE user_id = ? AND start_user_time < ? AND (end_user_time IS NULL OR end_user_time > ?) ORDER BY start_user_time")

let q_span_by_id = (T.(t2 int int) ->? S.row) ("SELECT " ^ span_cols ^ " FROM time_spans WHERE user_id = ? AND id = ?")
let q_span_tags = (T.int ->* T.(t2 string string)) "SELECT key, string_value FROM time_span_tags WHERE time_span_id = ? ORDER BY rowid"

let q_insert_span =
  (T.(t7 D.time S.opt_time D.time S.opt_time int int string) ->! T.int)
    "INSERT INTO time_spans (start_utc, end_utc, start_user_time, end_user_time, offset_utc, user_id, note) VALUES (?, ?, ?, ?, ?, ?, ?) RETURNING id"

let q_update_span =
  (T.(t7 D.time S.opt_time D.time S.opt_time int string int) ->. T.unit)
    "UPDATE time_spans SET start_utc = ?, end_utc = ?, start_user_time = ?, end_user_time = ?, offset_utc = ?, note = ? WHERE id = ?"

let q_insert_span_tag = (T.(t3 int string string) ->. T.unit) "INSERT INTO time_span_tags (time_span_id, key, string_value) VALUES (?, ?, ?)"
let q_delete_span_tags_of = (T.int ->. T.unit) "DELETE FROM time_span_tags WHERE time_span_id = ?"
let q_delete_span = (T.int ->. T.unit) "DELETE FROM time_spans WHERE id = ?"

(* timespan/suggestvalue.go *)
let q_suggest_values =
  (T.(t3 int string string) ->* T.string)
    "SELECT DISTINCT time_span_tags.string_value FROM time_span_tags JOIN time_spans ON time_spans.id = time_span_tags.time_span_id WHERE user_id = ? AND key = ? AND LOWER(string_value) LIKE LOWER(?) LIMIT 10"

let with_tags (module C : Caqti_lwt.CONNECTION) rows =
  Lwt_list.fold_left_s
    (fun acc (id, start_utc, end_utc, start_user, end_user, offset, note) ->
      match acc with
      | Error _ -> Lwt.return acc
      | Ok l ->
          Lwt_result.map
            (fun span_tags -> { Model.id; start_utc; end_utc; start_user; end_user; offset; note; span_tags } :: l)
            (C.collect_list q_span_tags id))
    (Ok []) rows
  |> Lwt_result.map List.rev

let spans q args =
  use (fun (module C : Caqti_lwt.CONNECTION) -> Lwt_result.bind (C.collect_list q args) (with_tags (module C)))

let timers user_id = spans q_timers user_id
let done_spans ~user_id ~limit ~offset = spans q_done_spans (user_id, limit, offset)
let spans_between ~user_id ~from ~to_ = spans q_spans_between (user_id, to_, from)

let span_by_id ~user_id id =
  Lwt.map (function [] -> None | s :: _ -> Some s)
    (use (fun (module C : Caqti_lwt.CONNECTION) ->
         Lwt_result.bind
           (Lwt_result.map Option.to_list (C.find_opt q_span_by_id (user_id, id)))
           (with_tags (module C))))

let suggest_values ~user_id ~key query =
  use (fun (module C : Caqti_lwt.CONNECTION) -> C.collect_list q_suggest_values (user_id, key, "%" ^ query ^ "%"))

(** [start] and [end_] are UTC Unix seconds; [offset] the user's zone offset
    in seconds, which gives the wall-clock times, as timespanToInternal. *)
let span_times ~start ~end_ ~offset =
  let o = Float.of_int offset in
  (start, end_, start +. o, Option.map (fun e -> e +. o) end_)

let check_span ~user_id ~start ~end_ tags =
  match end_ with
  | Some e when start > e -> Lwt.return (Error "start must be before end")
  | _ ->
      Lwt.map
        (fun defined -> Timespan.check_tags ~defined:(List.map (fun (t : Model.tag) -> t.key) defined) tags)
        (tags_of_user user_id)

let write_tags (module C : Caqti_lwt.CONNECTION) id tags =
  Lwt_list.fold_left_s
    (fun acc (k, v) -> match acc with Error _ -> Lwt.return acc | Ok () -> C.exec q_insert_span_tag (id, k, v))
    (Ok ()) tags

(** timespan/create.go *)
let create_span ~user_id ~start ~end_ ~offset ~tags ~note : (int, string) result Lwt.t =
  Lwt.bind (check_span ~user_id ~start ~end_ tags) (function
    | Error e -> Lwt.return (Error e)
    | Ok () ->
        let su, eu, sw, ew = span_times ~start ~end_ ~offset in
        Lwt.map Result.ok
          (use (fun (module C : Caqti_lwt.CONNECTION) ->
               C.with_transaction (fun () ->
                   Lwt_result.bind (C.find q_insert_span (su, eu, sw, ew, offset, user_id, note)) (fun id ->
                       Lwt_result.map (fun () -> id) (write_tags (module C) id tags))))))

(** timespan/update.go: replaces times, note and tags. *)
let update_span ~user_id ~id ~start ~end_ ~offset ~tags ~note : (unit, string) result Lwt.t =
  Lwt.bind (span_by_id ~user_id id) (function
    | None -> Lwt.return (Error (Printf.sprintf "time span with id %d does not exist" id))
    | Some _ ->
        Lwt.bind (check_span ~user_id ~start ~end_ tags) (function
          | Error e -> Lwt.return (Error e)
          | Ok () ->
              let su, eu, sw, ew = span_times ~start ~end_ ~offset in
              Lwt.map Result.ok
                (use (fun (module C : Caqti_lwt.CONNECTION) ->
                     C.with_transaction (fun () ->
                         Lwt_result.bind (C.exec q_update_span (su, eu, sw, ew, offset, note, id)) (fun () ->
                             Lwt_result.bind (C.exec q_delete_span_tags_of id) (fun () -> write_tags (module C) id tags)))))))

(** timespan/stop.go: ends a running span at [end_] (UTC), keeping its
    tags (gorm's Save writes back the ones Traggo deletes there). *)
let stop_span ~user_id ~id ~end_ ~offset : (unit, string) result Lwt.t =
  Lwt.bind (span_by_id ~user_id id) (function
    | None -> Lwt.return (Error (Printf.sprintf "time span with id %d does not exist" id))
    | Some s when s.end_utc <> None -> Lwt.return (Error (Printf.sprintf "timespan with id %d has already an end date" id))
    | Some s ->
        let end_ = max end_ s.start_utc in
        let su, eu, sw, ew = span_times ~start:s.start_utc ~end_:(Some end_) ~offset in
        Lwt.map Result.ok
          (use (fun (module C : Caqti_lwt.CONNECTION) -> C.exec q_update_span (su, eu, sw, ew, offset, s.note, id))))

(** timespan/remove.go *)
let delete_span ~user_id id : (unit, string) result Lwt.t =
  Lwt.bind (span_by_id ~user_id id) (function
    | None -> Lwt.return (Error (Printf.sprintf "timespan with id %d does not exist" id))
    | Some _ -> Lwt.map Result.ok (use (fun (module C : Caqti_lwt.CONNECTION) -> C.exec q_delete_span id)))

(* Settings: setting/get.go and usersettings.go. *)

let q_settings =
  (T.int ->? T.(t4 string string string string))
    {|SELECT COALESCE(theme, ''), COALESCE(date_locale, ''), COALESCE(first_day_of_the_week, ''), COALESCE(date_time_input_style, '') FROM user_settings WHERE user_id = ?|}

(* gorm's Save of a row with its primary key: an update, else an insert. *)
let q_save_settings =
  (T.(t5 int string string string string) ->. T.unit)
    {|INSERT INTO user_settings (user_id, theme, date_locale, first_day_of_the_week, date_time_input_style) VALUES (?, ?, ?, ?, ?)
      ON CONFLICT (user_id) DO UPDATE SET theme = excluded.theme, date_locale = excluded.date_locale,
      first_day_of_the_week = excluded.first_day_of_the_week, date_time_input_style = excluded.date_time_input_style|}

let settings user_id : Model.settings Lwt.t =
  Lwt.map
    (function
      | None -> Model.default_settings
      | Some (theme, locale, day, style) ->
          {
            Model.theme = Model.theme_of_string theme;
            date_locale = App_shared.Locale.of_string locale;
            first_day = Model.weekday_of_string day;
            input_style = Model.input_style_of_string style;
          })
    (use (fun (module C : Caqti_lwt.CONNECTION) -> C.find_opt q_settings user_id))

let save_settings user_id (s : Model.settings) =
  use (fun (module C : Caqti_lwt.CONNECTION) ->
      C.exec q_save_settings
        ( user_id,
          Model.theme_of_string s.theme,
          App_shared.Locale.to_string s.date_locale,
          Model.weekdays.(s.first_day),
          Model.input_style_to_string s.input_style ))

(* Statistics (statistics/summary.go): the time each tag value of [keys]
   took in each wall-clock range, spans cut at the range bounds, rounded to
   the second per span. [include_] keeps spans with one of those tags,
   [exclude] drops them. Every range comes back, in order, and each lists
   every key and value any range has, at 0 where it has none. Unlike
   Traggo's GROUP BY query_start, ranges that only share a start stay apart. *)

(* A fixed number of string parameters, as nested pairs. *)
let rec strings n : string list Caqti_type.t =
  let open Caqti_type in
  if n = 0 then custom ~encode:(fun _ -> Ok ()) ~decode:(fun () -> Ok []) unit
  else
    custom
      ~encode:(function x :: xs -> Ok (x, xs) | [] -> Error "too few parameters")
      ~decode:(fun (x, xs) -> Ok (x :: xs))
      (t2 string (strings (n - 1)))

let stats_sql ~ranges ~include_ ~exclude ~keys ~user_id =
  let filter tags noop =
    if tags = [] then noop else String.concat " OR " (List.map (fun _ -> "(tstx.key = ? AND tstx.string_value = ?)") tags)
  in
  let marks n = String.concat ", " (List.init n (fun _ -> "?")) in
  Printf.sprintf
    {|WITH dates(query_start, query_end) AS (VALUES %s)
SELECT query_start, query_end, key, string_value,
       sum(round((julianday(CASE WHEN end_user_time > query_end THEN query_end ELSE end_user_time END) -
                  julianday(CASE WHEN start_user_time < query_start THEN query_start ELSE start_user_time END))
                 * 24 * 60 * 60, 0))
FROM dates
JOIN time_span_tags tst
JOIN (SELECT * FROM time_spans tsx
      WHERE (EXISTS(SELECT tstx.key FROM time_span_tags AS tstx WHERE tstx.time_span_id = tsx.id AND (%s)))
        AND (NOT EXISTS(SELECT tstx.key FROM time_span_tags AS tstx WHERE tstx.time_span_id = tsx.id AND (%s)))
) AS ts ON ts.id = tst.time_span_id
WHERE key IN (%s) AND user_id = %d
  AND start_user_time <= query_end AND end_user_time >= query_start
GROUP BY query_start, query_end, key, string_value|}
    (String.concat ", " (List.map (fun _ -> "(?, ?)") ranges))
    (filter include_ "1 = 1") (filter exclude "1 != 1")
    (if keys = [] then "NULL" else marks (List.length keys))
    user_id

type stat = { key : string; value : string; seconds : float }

let stats ~user_id ~ranges ~keys ~include_ ~exclude : ((Timemath.t * Timemath.t * stat list) list, string) result Lwt.t =
  if ranges = [] then Lwt.return (Error "ranges may not be empty")
  else if List.exists (fun (a, b) -> Timemath.after a b) ranges then Lwt.return (Error "range start must be before range end")
  else
    let pairs = List.concat_map (fun (k, v) -> [ k; v ]) in
    let params =
      List.concat_map (fun (a, b) -> [ Timemath.to_sql a; Timemath.to_sql b ]) ranges @ pairs include_ @ pairs exclude @ keys
    in
    let q =
      (strings (List.length params) ->* T.(t5 string string string string float))
        (stats_sql ~ranges ~include_ ~exclude ~keys ~user_id)
    in
    Lwt.map (fun rows ->
    let per_range =
      List.map
        (fun (a, b) ->
          let s = Timemath.to_sql a and e = Timemath.to_sql b in
          ( a,
            b,
            List.filter_map
              (fun (qs, qe, key, value, seconds) -> if qs = s && qe = e then Some { key; value; seconds } else None)
              rows ))
        ranges
    in
    let all = List.sort_uniq compare (List.map (fun (_, _, k, v, _) -> (k, v)) rows) in
    Ok
      (List.map
         (fun (a, b, l) ->
           let missing =
             List.filter_map
               (fun (key, value) ->
                 if List.exists (fun s -> s.key = key && s.value = value) l then None else Some { key; value; seconds = 0. })
               all
           in
           (a, b, l @ missing))
         per_range))
      (use (fun (module C : Caqti_lwt.CONNECTION) -> C.collect_list q params))

(* Dashboards (dashboard/, dbrange/, entry/): every change checks that the
   dashboard is the user's, with Traggo's messages. A range of an entry must
   be one of the same dashboard; Traggo takes any range id. *)

module Dq = struct
  open Model.Dash

  let range_row =
    let open Caqti_type in
    product (fun id name editable from to_ -> { id; name; editable; from; to_ })
    @@ proj int (fun (r : named_range) -> r.id)
    @@ proj string (fun (r : named_range) -> r.name)
    @@ proj bool (fun (r : named_range) -> r.editable)
    @@ proj string (fun (r : named_range) -> r.from)
    @@ proj string (fun (r : named_range) -> r.to_)
    @@ proj_end

  (* id, title, total, type, keys, interval, range_id, range_from, range_to, mobile, desktop *)
  let entry_row =
    let open Caqti_type in
    t2 (t6 int string bool string string string) (t5 int string string string string)

  let entry_of_row ((id, title, total, chart, keys, interval), (range_id, from, to_, mobile, desktop)) filters =
    {
      id;
      title;
      total;
      chart = Option.value (Model.Dash.chart_of_string chart) ~default:Pie_chart;
      keys = List.filter (( <> ) "") (String.split_on_char ',' keys);
      interval = Option.value (Timemath.interval_of_string interval) ~default:Timemath.Single;
      range = (if range_id = -1 then Range (from, to_) else Range_id range_id);
      exclude = List.filter_map (fun (k, v, inc) -> if inc then None else Some (k, v)) filters;
      include_ = List.filter_map (fun (k, v, inc) -> if inc then Some (k, v) else None) filters;
      mobile = enhance_pos ~mobile:true (pos_of_json mobile);
      desktop = enhance_pos ~mobile:false (pos_of_json desktop);
    }
end

let q_dashboards = (T.int ->* T.(t2 int string)) "SELECT id, COALESCE(name, '') FROM dashboards WHERE user_id = ? ORDER BY id"
let q_dashboard = (T.(t2 int int) ->? T.(t2 int string)) "SELECT id, COALESCE(name, '') FROM dashboards WHERE user_id = ? AND id = ?"

let q_ranges =
  (T.int ->* Dq.range_row)
    {|SELECT id, COALESCE(name, ''), COALESCE(editable, 0), COALESCE("from", ''), COALESCE("to", '') FROM dashboard_ranges WHERE dashboard_id = ? ORDER BY id|}

let q_entries =
  (T.int ->* Dq.entry_row)
    {|SELECT id, COALESCE(title, ''), COALESCE(total, 0), COALESCE(type, ''), COALESCE(keys, ''), COALESCE(interval, ''),
             COALESCE(range_id, -1), COALESCE(range_from, ''), COALESCE(range_to, ''), COALESCE(mobile_position, ''), COALESCE(desktop_position, '')
      FROM dashboard_entries WHERE dashboard_id = ? ORDER BY id|}

let q_filters =
  (T.int ->* T.(t3 string string bool))
    "SELECT COALESCE(key, ''), COALESCE(string_value, ''), COALESCE(include, 0) FROM dashboard_tag_filters WHERE dashboard_entry_id = ? ORDER BY rowid"

let q_insert_dashboard = (T.(t2 int string) ->! T.int) "INSERT INTO dashboards (user_id, name) VALUES (?, ?) RETURNING id"
let q_rename_dashboard = (T.(t2 string int) ->. T.unit) "UPDATE dashboards SET name = ? WHERE id = ?"
let q_delete_dashboard = (T.int ->. T.unit) "DELETE FROM dashboards WHERE id = ?"

let q_range_dashboard = (T.int ->? T.int) "SELECT dashboard_id FROM dashboard_ranges WHERE id = ?"

let q_insert_range =
  (T.(t5 string int bool string string) ->! T.int)
    {|INSERT INTO dashboard_ranges (name, dashboard_id, editable, "from", "to") VALUES (?, ?, ?, ?, ?) RETURNING id|}

let q_update_range =
  (T.(t5 string bool string string int) ->. T.unit) {|UPDATE dashboard_ranges SET name = ?, editable = ?, "from" = ?, "to" = ? WHERE id = ?|}

let q_entries_of_range = (T.int ->* T.string) "SELECT COALESCE(title, '') FROM dashboard_entries WHERE range_id = ? ORDER BY id"
let q_delete_range = (T.int ->. T.unit) "DELETE FROM dashboard_ranges WHERE id = ?"
let q_entry_dashboard = (T.int ->? T.int) "SELECT dashboard_id FROM dashboard_entries WHERE id = ?"

let q_insert_entry =
  (T.(t2 (t6 int string bool string string string) (t5 int string string string string)) ->! T.int)
    {|INSERT INTO dashboard_entries (dashboard_id, title, total, type, keys, interval, range_id, range_from, range_to, mobile_position, desktop_position)
      VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?) RETURNING id|}

let q_update_entry =
  (T.(t2 (t6 string bool string string string int) (t5 string string string string int)) ->. T.unit)
    {|UPDATE dashboard_entries SET title = ?, total = ?, type = ?, keys = ?, interval = ?, range_id = ?, range_from = ?, range_to = ?,
      mobile_position = ?, desktop_position = ? WHERE id = ?|}

let q_delete_entry = (T.int ->. T.unit) "DELETE FROM dashboard_entries WHERE id = ?"
let q_delete_filters = (T.int ->. T.unit) "DELETE FROM dashboard_tag_filters WHERE dashboard_entry_id = ?"

let q_insert_filter =
  (T.(t4 int string string bool) ->. T.unit)
    "INSERT INTO dashboard_tag_filters (dashboard_entry_id, key, string_value, include) VALUES (?, ?, ?, ?)"

let full_dashboard (module C : Caqti_lwt.CONNECTION) (id, name) =
  let*? ranges = C.collect_list q_ranges id in
  let*? rows = C.collect_list q_entries id in
  let*? entries =
    Lwt_list.fold_left_s
      (fun acc ((((eid, _, _, _, _, _), _) as row)) ->
        match acc with
        | Error _ -> Lwt.return acc
        | Ok l -> Lwt_result.map (fun f -> Dq.entry_of_row row f :: l) (C.collect_list q_filters eid))
      (Ok []) rows
  in
  Lwt_result.return { Model.Dash.id; name; ranges; entries = List.rev entries }

let dashboards user_id =
  use (fun (module C : Caqti_lwt.CONNECTION) ->
      let*? l = C.collect_list q_dashboards user_id in
      Lwt_list.fold_left_s
        (fun acc d -> match acc with Error _ -> Lwt.return acc | Ok l -> Lwt_result.map (fun d -> d :: l) (full_dashboard (module C) d))
        (Ok []) l
      |> Lwt_result.map List.rev)

(** The user's dashboard, with its ranges and entries. *)
let dashboard ~user_id id =
  use (fun (module C : Caqti_lwt.CONNECTION) ->
      Lwt.bind (C.find_opt q_dashboard (user_id, id)) (function
        | Error e -> Lwt.return (Error e)
        | Ok None -> Lwt_result.return None
        | Ok (Some d) -> Lwt_result.map Option.some (full_dashboard (module C) d)))

let no_dashboard = "dashboard does not exist"

(* Runs [f] when the dashboard is the user's. *)
let owned ~user_id dashboard_id f =
  Lwt.bind
    (use (fun (module C : Caqti_lwt.CONNECTION) -> C.find_opt q_dashboard (user_id, dashboard_id)))
    (function None -> Lwt.return (Error no_dashboard) | Some _ -> f ())

let create_dashboard ~user_id ~name = use (fun (module C : Caqti_lwt.CONNECTION) -> C.find q_insert_dashboard (user_id, name))

let update_dashboard ~user_id ~id ~name =
  owned ~user_id id (fun () -> Lwt.map Result.ok (use (fun (module C : Caqti_lwt.CONNECTION) -> C.exec q_rename_dashboard (name, id))))

(** Its entries, their tag filters and its ranges go with it (ON DELETE CASCADE). *)
let remove_dashboard ~user_id id =
  owned ~user_id id (fun () -> Lwt.map Result.ok (use (fun (module C : Caqti_lwt.CONNECTION) -> C.exec q_delete_dashboard id)))

let validate_range (from, to_) =
  let now = Timemath.of_wall_seconds (Unix.gettimeofday ()) in
  match (Timemath.validate ~now from, Timemath.validate ~now to_) with
  | Error e, _ -> Error (Printf.sprintf "range from (%s) invalid: %s" from e)
  | _, Error e -> Error (Printf.sprintf "range to (%s) invalid: %s" to_ e)
  | Ok (), Ok () -> Ok ()

(* The dashboard of a range, when the range is of one of the user's. *)
let range_owner ~user_id id =
  Lwt.bind (use (fun (module C : Caqti_lwt.CONNECTION) -> C.find_opt q_range_dashboard id)) (function
    | None -> Lwt.return (Error "dashboard range does not exist")
    | Some d -> owned ~user_id d (fun () -> Lwt.return (Ok d)))

let add_range ~user_id ~dashboard_id (r : Model.Dash.named_range) =
  owned ~user_id dashboard_id (fun () ->
      match validate_range (r.from, r.to_) with
      | Error e -> Lwt.return (Error e)
      | Ok () ->
          Lwt.map Result.ok
            (use (fun (module C : Caqti_lwt.CONNECTION) -> C.find q_insert_range (r.name, dashboard_id, r.editable, r.from, r.to_))))

let update_range ~user_id (r : Model.Dash.named_range) =
  Lwt.bind (range_owner ~user_id r.id) (function
    | Error e -> Lwt.return (Error e)
    | Ok _ -> (
        match validate_range (r.from, r.to_) with
        | Error e -> Lwt.return (Error e)
        | Ok () ->
            Lwt.map Result.ok
              (use (fun (module C : Caqti_lwt.CONNECTION) -> C.exec q_update_range (r.name, r.editable, r.from, r.to_, r.id)))))

let remove_range ~user_id id =
  Lwt.bind (range_owner ~user_id id) (function
    | Error e -> Lwt.return (Error e)
    | Ok _ ->
        use (fun (module C : Caqti_lwt.CONNECTION) ->
            Lwt.bind (C.collect_list q_entries_of_range id) (function
              | Error e -> Lwt.return (Error e)
              | Ok (_ :: _ as titles) -> Lwt.return (Ok (Error ("range is used in entries: " ^ String.concat "," titles)))
              | Ok [] -> Lwt_result.map Result.ok (C.exec q_delete_range id))))

(** entry/tagcheck.go *)
let tags_duplicates ~exclude ~include_ =
  let tags = List.map (fun t -> (t, false)) exclude @ List.map (fun t -> (t, true)) include_ in
  let rec go seen = function
    | [] -> Ok ()
    | (((k, v), inc) as t) :: rest ->
        if List.mem t seen then
          Error (Printf.sprintf "%s tags: tag '%s' is present multiple times" (if inc then "include" else "exclude") (k ^ ":" ^ v))
        else if List.mem ((k, v), not inc) seen then
          Error (Printf.sprintf "tag '%s' is present in both exclude tags and include tags" (k ^ ":" ^ v))
        else go (t :: seen) rest
  in
  go [] tags

(* The checks of entry/add.go and update.go, in their order. *)
let check_entry ~user_id ~dashboard_id (e : Model.Dash.entry) =
  match tags_duplicates ~exclude:e.exclude ~include_:e.include_ with
  | Error m -> Lwt.return (Error m)
  | Ok () when e.keys = [] -> Lwt.return (Error "at least one tag is required")
  | Ok () -> (
      match e.range with
      | Range (from, to_) -> Lwt.return (validate_range (from, to_))
      | Range_id id ->
          Lwt.map
            (function Ok d when d = dashboard_id -> Ok () | Ok _ -> Error "dashboard range does not exist" | Error m -> Error m)
            (range_owner ~user_id id))

let entry_fields (e : Model.Dash.entry) =
  let range_id, from, to_ = match e.range with Range_id id -> (id, "", "") | Range (f, t) -> (-1, f, t) in
  ( (e.title, e.total, Model.Dash.chart_to_string e.chart, String.concat "," e.keys, Timemath.interval_to_string e.interval),
    (range_id, from, to_, Model.Dash.pos_to_json e.mobile, Model.Dash.pos_to_json e.desktop) )

let save_filters (module C : Caqti_lwt.CONNECTION) id (e : Model.Dash.entry) =
  Lwt_list.fold_left_s
    (fun acc (k, v, inc) -> match acc with Error _ -> Lwt.return acc | Ok () -> C.exec q_insert_filter (id, k, v, inc))
    (Ok ())
    (List.map (fun (k, v) -> (k, v, false)) e.exclude @ List.map (fun (k, v) -> (k, v, true)) e.include_)

(** Adds [e] (its id unused) to the dashboard and returns its id. *)
let add_entry ~user_id ~dashboard_id (e : Model.Dash.entry) =
  owned ~user_id dashboard_id (fun () ->
      Lwt.bind (check_entry ~user_id ~dashboard_id e) (function
        | Error m -> Lwt.return (Error m)
        | Ok () ->
            let (title, total, chart, keys, interval), (range_id, from, to_, mobile, desktop) = entry_fields e in
            Lwt.map Result.ok
              (use (fun (module C : Caqti_lwt.CONNECTION) ->
                   C.with_transaction (fun () ->
                       let*? id =
                         C.find q_insert_entry
                           ((dashboard_id, title, total, chart, keys, interval), (range_id, from, to_, mobile, desktop))
                       in
                       let*? () = save_filters (module C) id e in
                       Lwt_result.return id)))))

(* The dashboard of an entry, when it is one of the user's. *)
let entry_owner ~user_id id =
  Lwt.bind (use (fun (module C : Caqti_lwt.CONNECTION) -> C.find_opt q_entry_dashboard id)) (function
    | None -> Lwt.return (Error "entry does not exist")
    | Some d -> owned ~user_id d (fun () -> Lwt.return (Ok d)))

(** Replaces entry [e.id], its tag filters too. *)
let update_entry ~user_id (e : Model.Dash.entry) =
  Lwt.bind (entry_owner ~user_id e.id) (function
    | Error m -> Lwt.return (Error m)
    | Ok dashboard_id ->
        Lwt.bind (check_entry ~user_id ~dashboard_id e) (function
          | Error m -> Lwt.return (Error m)
          | Ok () ->
              let (title, total, chart, keys, interval), (range_id, from, to_, mobile, desktop) = entry_fields e in
              Lwt.map Result.ok
                (use (fun (module C : Caqti_lwt.CONNECTION) ->
                     C.with_transaction (fun () ->
                         let*? () = C.exec q_delete_filters e.id in
                         let*? () = save_filters (module C) e.id e in
                         C.exec q_update_entry ((title, total, chart, keys, interval, range_id), (from, to_, mobile, desktop, e.id)))))))

let remove_entry ~user_id id =
  Lwt.bind (entry_owner ~user_id id) (function
    | Error m -> Lwt.return (Error m)
    | Ok _ -> Lwt.map Result.ok (use (fun (module C : Caqti_lwt.CONNECTION) -> C.exec q_delete_entry id)))

(** The (id, name) of the user's dashboards, for the drawer. *)
let dashboard_names user_id = use (fun (module C : Caqti_lwt.CONNECTION) -> C.collect_list q_dashboards user_id)
