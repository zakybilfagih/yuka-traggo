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
             Lwt.return (redirect (App_shared.Query.with_query "/user/devices" [ ("reveal", Ui.reveal ~user:s.user.id d.token) ]))))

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

(* From the tag input of a time span, the form comes back with ?back=. *)
let tag_create req =
  Ui.posted req (fun s fields ->
      let back = List.assoc_opt "back" fields |> Option.map (fun b -> Ui.safe_next (Some b)) in
      Ui.lwt
        (Lwt.map
           (function
             | Ok _ -> redirect (Option.value back ~default:tags_page)
             | Error m ->
                 redirect
                   (App_shared.Query.with_query "/user/tags/new"
                      ([ ("alert", m); ("key", Ui.field fields "key") ] @ match back with Some b -> [ ("back", b) ] | None -> [])))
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

(* Time spans: timespan/create.go, update.go, stop.go, remove.go, and the
   web UI's Continue (a new timer with the same tags and note). *)

let list_page = "/timesheet/list"

(* The page to go back to: the list, or the calendar, which posts its URL
   as back. *)
let back_of fields = match List.assoc_opt "back" fields with Some b when b <> "" -> Ui.safe_next (Some b) | _ -> list_page
let alert_back req back m = Ui.go req (Ui.with_alert back m)

(* The tags of the tag field. A key the user has not defined goes to the
   Create Tag page, as the tag input's "create tag" item, and back after;
   [prefill] keeps the field of the list there. *)
let resolve_tags req (s : Ui.session) ~back ?prefill str k =
  let* defined = Db.tags_of_user s.user.id in
  let known key = List.exists (fun (t : Model.tag) -> t.key = key) defined in
  let create key =
    let back = match prefill with Some p when back = list_page -> App_shared.Query.with_query list_page [ ("prefill", p) ] | _ -> back in
    Lwt.return (Ui.go req (App_shared.Query.with_query "/user/tags/new" [ ("key", key); ("back", back) ]))
  in
  match Timespan.parse_tags str with
  | Error (`Colons t) -> Lwt.return (alert_back req back (t ^ " has too many colons"))
  | Error (`No_value key) when not (known key) -> create key
  | Error (`No_value key) -> Lwt.return (alert_back req back (Printf.sprintf "'%s' requires a value" key))
  | Ok tags -> (
      match List.find_opt (fun (key, _) -> not (known key)) tags with Some (key, _) -> create key | None -> k tags)

(* A datetime-local field as UTC; [stored] (UTC, wall) is kept, with its
   seconds, while the field shows it unchanged. *)
let time_field fields name ~offset ~stored =
  match (List.assoc_opt name fields, stored) with
  | (None | Some ""), Some (utc, _) -> Some utc
  | (None | Some ""), None -> None
  | Some v, Some (utc, wall) when v = Timespan.to_local wall -> Some utc
  | Some v, _ -> Option.map (fun w -> w -. Float.of_int offset) (Timespan.of_local v)

let result req back = function Ok _ -> Ui.go req back | Error m -> alert_back req back m

(* The tracker: a timer from now, or (Manual, and a selection on the
   calendar) a span from start to end. *)
let span_create req =
  Ui.posted req (fun s fields ->
      let offset = Ui.offset req in
      let back = back_of fields in
      let str = Ui.field fields "tags" in
      Ui.lwt
        (resolve_tags req s ~back ~prefill:str str (fun tags ->
             let now = Unix.gettimeofday () in
             let start, end_ =
               match (time_field fields "start" ~offset ~stored:None, time_field fields "end" ~offset ~stored:None) with
               | Some st, Some e -> (st, Some (if e < st then st +. 900. else e))
               | _ -> (now, None)
             in
             Lwt.map (result req back) (Db.create_span ~user_id:s.user.id ~start ~end_ ~offset ~tags ~note:""))))

let own_span req (s : Ui.session) ~back id k =
  Ui.lwt
    (let* sp = Db.span_by_id ~user_id:s.user.id id in
     match sp with
     | None -> Lwt.return (alert_back req back (Printf.sprintf "time span with id %d does not exist" id))
     | Some sp -> k sp)

(* The autosave of a span card, and a move or resize on the calendar. As
   the web UI, an end before the start moves the end to 15 minutes after
   it. Tags and a note not in the form stay. *)
let span_update req ~id =
  Ui.posted req (fun s fields ->
      let offset = Ui.offset req in
      let back = back_of fields in
      own_span req s ~back id (fun sp ->
          let str = match List.assoc_opt "tags" fields with Some t -> t | None -> Timespan.tags_to_string sp.span_tags in
          resolve_tags req s ~back str (fun tags ->
              let start =
                Option.value (time_field fields "start" ~offset ~stored:(Some (sp.start_utc, sp.start_user))) ~default:sp.start_utc
              in
              let end_ =
                match (sp.end_utc, sp.end_user) with
                | Some e, Some ew ->
                    let e = Option.value (time_field fields "end" ~offset ~stored:(Some (e, ew))) ~default:e in
                    Some (if e < start then start +. 900. else e)
                | _ -> None
              in
              let note = Option.value (List.assoc_opt "note" fields) ~default:sp.note in
              Lwt.map (result req back) (Db.update_span ~user_id:s.user.id ~id ~start ~end_ ~offset ~tags ~note))))

let span_stop req ~id =
  Ui.posted req (fun s fields ->
      Ui.lwt
        (Lwt.map (result req (back_of fields))
           (Db.stop_span ~user_id:s.user.id ~id ~end_:(Unix.gettimeofday ()) ~offset:(Ui.offset req))))

let span_continue req ~id =
  Ui.posted req (fun s fields ->
      let back = back_of fields in
      own_span req s ~back id (fun sp ->
          Lwt.map (result req back)
            (Db.create_span ~user_id:s.user.id ~start:(Unix.gettimeofday ()) ~end_:None ~offset:(Ui.offset req)
               ~tags:sp.span_tags ~note:sp.note)))

let span_delete req ~id =
  Ui.posted req (fun s fields -> Ui.lwt (Lwt.map (result req (back_of fields)) (Db.delete_span ~user_id:s.user.id id)))

(* setting/usersettings.go's SetUserSettings, with the message of the
   SettingsPage's snackbar for the setting that changed. *)
let settings_update req =
  Ui.posted req (fun s fields ->
      let old = s.settings in
      let field name ~default = match List.assoc_opt name fields with Some v -> v | None -> default in
      let next =
        {
          Model.date_locale =
            App_shared.Locale.of_string (field "date_locale" ~default:(App_shared.Locale.to_string old.date_locale));
          theme = Model.theme_of_string (field "theme" ~default:old.theme);
          first_day = Model.weekday_of_string (field "first_day" ~default:Model.weekdays.(old.first_day));
          input_style = Model.input_style_of_string (field "input_style" ~default:(Model.input_style_to_string old.input_style));
        }
      in
      let changed =
        if next.date_locale <> old.date_locale then Some "date locale changed"
        else if next.theme <> old.theme then Some "theme changed"
        else if next.first_day <> old.first_day then Some "first day of the week changed"
        else if next.input_style <> old.input_style then Some "datetime input style changed"
        else None
      in
      Ui.lwt
        (Lwt.map
           (fun () ->
             Ui.go req
               (match changed with Some m -> App_shared.Query.with_query "/user/settings" [ ("changed", m) ] | None -> "/user/settings"))
           (Db.save_settings s.user.id next)))

let register () =
  Yuka.Server.Action.implement App_shared.Actions.suggest_values (fun req input ->
      Yuka.Async.bind (Yuka_server.to_async (Ui.find req)) (function
        | None -> Yuka.Server.Action.reject "You are not signed in"
        | Some s -> (
            match input with
            | [ key; q ] -> Yuka_server.to_async (Db.suggest_values ~user_id:s.user.id ~key q)
            | _ -> Yuka.Async.return [])))

(* Dashboards: dashboard/, dbrange/ and entry/ *)

let dashboards_page = "/dashboards"
let result_to req back = function Ok _ -> Ui.go req back | Error m -> alert_back req back m

let dashboard_create req =
  Ui.posted req (fun s fields ->
      Ui.lwt (Lwt.map (fun _ -> redirect dashboards_page) (Db.create_dashboard ~user_id:s.user.id ~name:(Ui.field fields "name"))))

let dashboard_update req ~id =
  Ui.posted req (fun s fields ->
      Ui.lwt (Lwt.map (result_to req dashboards_page) (Db.update_dashboard ~user_id:s.user.id ~id ~name:(Ui.field fields "name"))))

let dashboard_delete req ~id =
  Ui.posted req (fun s _ -> Ui.lwt (Lwt.map (result_to req dashboards_page) (Db.remove_dashboard ~user_id:s.user.id id)))

(* The + of DateRanges.tsx: an editable "new range" of this week. *)
let range_create req ~id =
  Ui.posted req (fun s fields ->
      let back = back_of fields in
      Ui.lwt
        (Lwt.map (result_to req back)
           (Db.add_range ~user_id:s.user.id ~dashboard_id:id
              { Model.Dash.id = 0; name = "new range"; editable = true; from = "now/w"; to_ = "now/w" })))

(* The range of the user's dashboards with this id. *)
let own_range (s : Ui.session) id =
  Lwt.map
    (List.find_map (fun (d : Model.Dash.dashboard) -> List.find_opt (fun (r : Model.Dash.named_range) -> r.id = id) d.ranges))
    (Db.dashboards s.user.id)

let with_range req s ~back id k =
  Ui.lwt
    (Lwt.bind (own_range s id) (function
      | None -> Lwt.return (alert_back req back "dashboard range does not exist")
      | Some r -> Lwt.map (result_to req back) (k r)))

(* A change of its name or bounds, saved as it is typed. *)
let range_update req ~id =
  Ui.posted req (fun s fields ->
      let back = back_of fields in
      with_range req s ~back id (fun r ->
          let f k d = match List.assoc_opt k fields with Some v -> v | None -> d in
          Db.update_range ~user_id:s.user.id { r with name = f "name" r.name; from = f "from" r.from; to_ = f "to" r.to_ }))

(* make static / make editable *)
let range_toggle req ~id =
  Ui.posted req (fun s fields ->
      let back = back_of fields in
      with_range req s ~back id (fun r -> Db.update_range ~user_id:s.user.id { r with editable = not r.editable }))

let range_delete req ~id =
  Ui.posted req (fun s fields ->
      let back = back_of fields in
      Ui.lwt (Lwt.map (result_to req back) (Db.remove_range ~user_id:s.user.id id)))

(* The fields of the entry form: tags are keys, exclude and include
   key:value pairs, each separated by spaces or commas. *)
let words str = String.split_on_char ' ' (String.map (fun c -> if c = ',' then ' ' else c) str) |> List.filter (( <> ) "")

let entry_of_fields ~id fields : (Model.Dash.entry, string) result =
  let f = Ui.field fields in
  let pairs name =
    List.fold_right
      (fun w acc ->
        match (acc, String.index_opt w ':') with
        | Error _, _ -> acc
        | Ok l, Some i when i > 0 && i < String.length w - 1 -> Ok ((String.sub w 0 i, String.sub w (i + 1) (String.length w - i - 1)) :: l)
        | Ok _, _ -> Error (Printf.sprintf "%s tags: '%s' must be key:value" name w))
      (words (f name)) (Ok [])
  in
  let int k d = Option.value (int_of_string_opt (f k)) ~default:d in
  let pos p (d : Model.Dash.pos) = { Model.Dash.x = int (p ^ "x") d.x; y = int (p ^ "y") d.y; w = int (p ^ "w") d.w; h = int (p ^ "h") d.h } in
  match (pairs "exclude", pairs "include") with
  | Error m, _ | _, Error m -> Error m
  | Ok exclude, Ok include_ -> (
      let range =
        if f "range" = "global" then Option.map (fun r -> Model.Dash.Range_id r) (int_of_string_opt (f "range_id"))
        else Some (Model.Dash.Range (String.trim (f "from"), String.trim (f "to")))
      in
      match range with
      | None -> Error "select a date range"
      | Some range when String.trim (f "title") = "" -> ignore range; Error "title is required"
      | Some range ->
          Ok
            {
              Model.Dash.id;
              title = f "title";
              total = f "total" = "on";
              chart = Option.value (Model.Dash.chart_of_string (f "type")) ~default:Model.Dash.Pie_chart;
              keys = List.map String.lowercase_ascii (words (f "tags"));
              interval = Option.value (Timemath.interval_of_string (f "interval")) ~default:Timemath.Single;
              range;
              exclude;
              include_;
              desktop = pos "d" { x = 0; y = 0; w = 6; h = 6 };
              mobile = pos "m" { x = 0; y = 0; w = 1; h = 2 };
            })

(* A refused form goes back to itself with its fields. *)
let entry_refused req ~form fields m =
  let draft = Uri.encoded_of_query (List.filter_map (fun (k, v) -> if k = "back" then None else Some (k, [ v ])) fields) in
  Ui.go req (App_shared.Query.with_query form [ ("alert", m); ("draft", draft) ])

let mobile_query back = if String.length back > 0 && Option.is_some (Uri.get_query_param (Uri.of_string back) "mobile") then "?mobile=true" else ""

let entry_create req ~id =
  Ui.posted req (fun s fields ->
      let back = back_of fields in
      let form = Printf.sprintf "/dashboard/%d/entries/new%s" id (mobile_query back) in
      match entry_of_fields ~id:0 fields with
      | Error m -> entry_refused req ~form fields m
      | Ok e ->
          Ui.lwt
            (Lwt.map
               (function Ok _ -> Ui.go req back | Error m -> entry_refused req ~form fields m)
               (Db.add_entry ~user_id:s.user.id ~dashboard_id:id e)))

let entry_update req ~id =
  Ui.posted req (fun s fields ->
      let back = back_of fields in
      Ui.lwt
        (Lwt.bind (Db.dashboards s.user.id) (fun ds ->
             match List.find_opt (fun (d : Model.Dash.dashboard) -> List.exists (fun (e : Model.Dash.entry) -> e.id = id) d.entries) ds with
             | None -> Lwt.return (alert_back req back "entry does not exist")
             | Some d -> (
                 let form = Printf.sprintf "/dashboard/%d/entries/%d%s" d.id id (mobile_query back) in
                 match entry_of_fields ~id fields with
                 | Error m -> Lwt.return (entry_refused req ~form fields m)
                 | Ok e ->
                     Lwt.map
                       (function Ok _ -> Ui.go req back | Error m -> entry_refused req ~form fields m)
                       (Db.update_entry ~user_id:s.user.id e)))))

let entry_delete req ~id =
  Ui.posted req (fun s fields ->
      let back = back_of fields in
      Ui.lwt (Lwt.map (result_to req back) (Db.remove_entry ~user_id:s.user.id id)))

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
