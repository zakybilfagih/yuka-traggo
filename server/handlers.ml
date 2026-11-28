(* The plain posts of the web UI: sign-in and sign-out, which set and drop
   the session cookie (a form action cannot), and the drags of the calendar
   and of a dashboard. The other forms are form actions (forms.ml). *)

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

(* The drags of the calendar (client/main.ml): a selection posts a new
   span, a move or a resize the span's start and end. They post in the
   background with the header yuka-autosave, as the time span form, and
   follow the page the answer names. *)
let answered req back p =
  Yuka.Async.bind p (function
    | Ok (a : App_shared.Actions.answer) -> Ui.go req a.go
    | Error errors -> Ui.go req (Ui.with_alert back (String.concat ", " (List.map snd errors))))

let span_fields fields ~id : App_shared.Actions.span_save =
  let opt k = List.assoc_opt k fields in
  let all k = Option.to_list (opt k) in
  { id; tags = all "tags"; note = all "note"; start = opt "start"; end_ = opt "end"; op = None; back = opt "back" }

let back_of fields = Forms.back_or Forms.list_page (List.assoc_opt "back" fields)

let span_create req =
  Yuka.Async.bind (Ui.form req) (fun fields -> answered req (back_of fields) (Forms.span_save req (span_fields fields ~id:None)))

let span_update req ~id =
  Yuka.Async.bind (Ui.form req) (fun fields -> answered req (back_of fields) (Forms.span_save req (span_fields fields ~id:(Some id))))

let alert_back req back m = Ui.go req (Ui.with_alert back m)
let result_to req back = function Ok _ -> Ui.go req back | Error m -> alert_back req back m

(* DashboardPage.tsx's UpdatePos: the drag or resize of an entry in the
   desktop or mobile view (client/main.ml). *)
let entry_pos req ~id =
  Ui.posted req (fun s fields ->
      let back = back_of fields in
      Ui.lwt
        (Lwt.bind (Db.dashboards s.user.id) (fun ds ->
             match List.find_map (fun (d : Model.Dash.dashboard) -> List.find_opt (fun (e : Model.Dash.entry) -> e.id = id) d.entries) ds with
             | None -> Lwt.return (alert_back req back "entry does not exist")
             | Some e ->
                 let int k d = Option.value (int_of_string_opt (Ui.field fields k)) ~default:d in
                 let mobile = Ui.field fields "view" = "mobile" in
                 let old = if mobile then e.mobile else e.desktop in
                 let p = { Model.Dash.x = max 0 (int "x" old.x); y = max 0 (int "y" old.y); w = int "w" old.w; h = int "h" old.h } in
                 let p = Model.Dash.enhance_pos ~mobile p in
                 let e = if mobile then { e with mobile = p } else { e with desktop = p } in
                 Lwt.map (result_to req back) (Db.update_entry ~user_id:s.user.id e))))

let register () =
  Forms.register ();
  Yuka.Server.Action.implement App_shared.Actions.suggest_values (fun req input ->
      Yuka.Async.bind (Yuka_server.to_async (Ui.find req)) (function
        | None -> Yuka.Server.Action.reject "You are not signed in"
        | Some s -> (
            match input with
            | [ key; q ] -> Yuka_server.to_async (Db.suggest_values ~user_id:s.user.id ~key q)
            | _ -> Yuka.Async.return [])))
