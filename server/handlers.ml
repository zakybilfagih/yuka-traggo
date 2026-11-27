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
