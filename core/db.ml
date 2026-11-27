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
