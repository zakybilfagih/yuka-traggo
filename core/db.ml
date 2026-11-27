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
