(* The POST forms of the web UI. Each answers 303, so every form works
   without JavaScript. *)

open Traggo_core

let ( let* ) = Lwt.bind
let redirect = Ui.redirect

(* device/create.go's Login, with the web UI's arguments (ui/src/gql/user.ts):
   the device is "web ui", LongExpiry with Remember Me, else ShortExpiry,
   and its cookie lasts as long as the device type. *)
let login req =
  Yuka.Async.bind (Ui.form req) (fun fields ->
      Ui.lwt
        (let* u = Db.user_by_name (Ui.field fields "username") in
         match u with
         | Some u when Password.compare ~hash:u.pass (Ui.field fields "password") -> (
             let type_ = if Ui.field fields "remember" = "on" then Model.Long_expiry else Model.Short_expiry in
             let* d = Db.create_device ~user_id:u.id ~name:"web ui" ~type_ in
             match Ui.set_cookie d.token ~max_age:(Model.device_seconds type_) with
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
