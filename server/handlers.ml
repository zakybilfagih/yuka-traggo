(* The POST forms of the web UI. Each answers 303, so every form works
   without JavaScript. *)

open Traggo_core

let ( let* ) = Lwt.bind
let redirect = Ui.redirect

(* device/create.go's Login, with the web UI's arguments (ui/src/gql/user.ts):
   the device is "web ui", LongExpiry with Remember Me, else ShortExpiry.
   Traggo gives the cookie the device's seconds and moves that on with
   active_at; a loader cannot set a cookie, so this one lasts 400 days (as
   long as browsers keep one) and the device's active_at alone decides the
   expiry (Ui.find). *)
let login req =
  Yuka.Async.bind (Ui.form req) (fun fields ->
      Ui.lwt
        (let* u = Db.user_by_name (Ui.field fields "username") in
         match u with
         | Some u when Password.compare ~hash:u.pass (Ui.field fields "password") -> (
             let type_ = if Ui.field fields "remember" = "on" then Model.Long_expiry else Model.Short_expiry in
             let* d = Db.create_device ~user_id:u.id ~name:"web ui" ~type_ in
             match Ui.set_cookie d.token ~max_age:(400 * 24 * 3600) with
             | Ok h -> Lwt.return (redirect ~headers:[ h ] "/timesheet/list")
             | Error m -> Lwt.return (Yuka.Server.text ~status:500 m))
         | _ -> Lwt.return (redirect "/user/login?failed=true")))

(* device/remove_current.go: deletes the device of the session. *)
let logout req =
  Ui.posted req (fun s _ ->
      Ui.lwt
        (let* () = Db.delete_device s.device.id in
         let headers = match Yuka.Server.Cookie.drop Ui.cookie_name with Ok h -> [ h ] | Error _ -> [] in
         Lwt.return (redirect ~headers "/user/login")))

let device_type fields = Model.device_type_of_string (Ui.field fields "type")

(* The device [id] of the session's user, else back to the list. *)
let own_device (s : Ui.session) id f =
  Ui.lwt
    (let* d = Db.device_by_id id in
     match d with
     | Some d when d.user_id = s.user.id -> f d
     | _ -> Lwt.return (redirect "/user/devices?alert=device%20not%20found"))

(* device/create.go's CreateDevice: the token is shown once. *)
let device_create req =
  Ui.posted req (fun s fields ->
      match device_type fields with
      | None -> redirect "/user/devices/new?alert=unknown%20device%20type"
      | Some type_ ->
          Ui.lwt
            (let* d = Db.create_device ~user_id:s.user.id ~name:(Ui.field fields "name") ~type_ in
             Lwt.return (redirect (Yuka.Router.with_query "/user/devices" [ ("reveal", Ui.reveal ~user:s.user.id d.token) ]))))

(* device/update.go *)
let device_update req ~id =
  Ui.posted req (fun s fields ->
      match device_type fields with
      | None -> redirect "/user/devices?alert=unknown%20device%20type"
      | Some type_ ->
          own_device s id (fun d ->
              Lwt.map (fun () -> redirect "/user/devices") (Db.update_device { d with name = Ui.field fields "name"; type_ })))

(* device/remove.go. Deleting the current device signs this browser out. *)
let device_delete req ~id =
  Ui.posted req (fun s _ -> own_device s id (fun d -> Lwt.map (fun () -> redirect "/user/devices") (Db.delete_device d.id)))

(* Users, for admins: user/create.go, update.go, remove.go *)

let users_page = "/admin/users"

(* user/create.go: a name that exists is refused. *)
let user_create req =
  Ui.posted_admin req (fun _ fields ->
      let name = Ui.field fields "name" in
      Ui.lwt
        (let* existing = Db.user_by_name name in
         match existing with
         | Some _ -> Lwt.return (redirect (Ui.with_alert "/admin/users/new" (Printf.sprintf "user with name '%s' does already exist" name)))
         | None ->
             let pass = Password.create ~strength:!Ui.pass_strength (Ui.field fields "pass") in
             let* _ = Db.create_user ~name ~pass ~admin:(Ui.field fields "admin" = "on") in
             Lwt.return (redirect users_page)))

(* user/update.go: an empty password keeps the old one (the web UI sends none).
   Traggo leaves a taken name to the unique index, which fails the update; here
   it is refused with a message. *)
let user_update req ~id =
  Ui.posted_admin req (fun _ fields ->
      let name = Ui.field fields "name" in
      Ui.lwt
        (let* u = Db.user_by_id id in
         let* taken = Db.user_by_name name in
         match (u, taken) with
         | None, _ -> Lwt.return (redirect (Ui.with_alert users_page (Printf.sprintf "user with id %d does not exist" id)))
         | Some _, Some other when other.id <> id ->
             Lwt.return (redirect (Ui.with_alert users_page (Printf.sprintf "user with name '%s' does already exist" name)))
         | Some u, _ ->
             let pass =
               match Ui.field fields "pass" with "" -> u.pass | p -> Password.create ~strength:!Ui.pass_strength p
             in
             Lwt.map (fun () -> redirect users_page) (Db.update_user { u with name; pass; admin = Ui.field fields "admin" = "on" })))

(* user/remove.go. Deleting oneself deletes one's devices, so it signs out. *)
let user_delete req ~id =
  Ui.posted_admin req (fun _ _ ->
      Ui.lwt
        (let* u = Db.user_by_id id in
         match u with
         | None -> Lwt.return (redirect (Ui.with_alert users_page (Printf.sprintf "user with id %d does not exist" id)))
         | Some u -> Lwt.map (fun () -> redirect users_page) (Db.delete_user u.id)))

(* Tags: tag/create.go, update.go, remove.go *)

let tags_page = "/user/tags"

let tag_create req =
  Ui.posted req (fun s fields ->
      Ui.lwt
        (Lwt.map
           (function
             | Ok _ -> redirect tags_page
             | Error m -> redirect (Ui.with_alert "/user/tags/new" m))
           (Db.create_tag ~user_id:s.user.id ~key:(Ui.field fields "key") ~color:(Ui.field fields "color"))))

let tag_update req ~key =
  Ui.posted req (fun s fields ->
      let new_key = match List.assoc_opt "key" fields with Some k -> k | None -> key in
      Ui.lwt
        (Lwt.map
           (function Ok () -> redirect tags_page | Error m -> redirect (Ui.with_alert tags_page m))
           (Db.update_tag ~user_id:s.user.id ~key ~new_key ~color:(Ui.field fields "color"))))

let tag_delete req ~key =
  Ui.posted req (fun s _ ->
      Ui.lwt
        (Lwt.map
           (function Ok () -> redirect tags_page | Error m -> redirect (Ui.with_alert tags_page m))
           (Db.delete_tag ~user_id:s.user.id key)))
