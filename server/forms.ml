(* The forms of the web UI (App_shared.Actions, the Post_form island): each
   checks the session, changes what Traggo's resolver of the same name
   changes, and answers the page to go to, or the error the form shows. *)

open Traggo_core
module A = App_shared.Actions

let ( let* ) = Lwt.bind

type 'f answer = (A.answer, 'f Yuka.Form.errors) result Lwt.t

let go ?(stay = false) url : _ answer = Lwt.return (Ok { A.go = url; stay })
let fail m : _ answer = Lwt.return (Error [ (None, m) ])

(* Ok goes to [url], an error shows in the form. *)
let then_go url p = Lwt.bind p (function Ok _ -> go url | Error m -> fail m)

let signed req f =
  Yuka.Async.bind (Yuka_server.to_async (Ui.find req)) (function
    | None -> Yuka.Async.return (Ok { A.go = "/user/login"; stay = false })
    | Some s -> Yuka_server.to_async (f s))

let back_or default = function Some b when b <> "" -> Ui.safe_next (Some b) | _ -> default

let list_page = "/timesheet/list"
let devices_page = "/user/devices"
let users_page = "/admin/users"
let tags_page = "/user/tags"
let dashboards_page = "/dashboards"

(* The tags of a tag field: [`Create url], the Create Tag page of a key the
   user has not defined (the tag input's "create tag" item), which comes
   back to [back]; [prefill] keeps the tracker's field there. *)
let resolve_tags (s : Ui.session) ~back ?prefill str =
  let* defined = Db.tags_of_user s.user.id in
  let known key = List.exists (fun (t : Model.tag) -> t.key = key) defined in
  let create key =
    let back = match prefill with Some p when back = list_page -> App_shared.Query.with_query list_page [ ("prefill", p) ] | _ -> back in
    `Create (App_shared.Query.with_query "/user/tags/new" [ ("key", key); ("back", back) ])
  in
  Lwt.return
    (match Timespan.parse_tags str with
    | Error (`Colons t) -> `Error (t ^ " has too many colons")
    | Error (`No_value key) when not (known key) -> create key
    | Error (`No_value key) -> `Error (Printf.sprintf "'%s' requires a value" key)
    | Ok tags -> ( match List.find_opt (fun (key, _) -> not (known key)) tags with Some (key, _) -> create key | None -> `Tags tags))

(* A datetime-local value as UTC; [stored] (UTC, wall) is kept, with its
   seconds, while the field shows it unchanged. *)
let time_value value ~offset ~stored =
  match (value, stored) with
  | (None | Some ""), Some (utc, _) -> Some utc
  | (None | Some ""), None -> None
  | Some v, Some (utc, wall) when v = Timespan.to_local wall -> Some utc
  | Some v, _ -> Option.map (fun w -> w -. Float.of_int offset) (Timespan.of_local v)

(* The buttons of one press: delete, stop, continue, a new range... *)
let act req ({ target; back } : A.act) =
  signed req (fun s ->
      let user_id = s.user.id in
      let offset = Ui.offset req in
      let now = Unix.gettimeofday () in
      match target with
      | Device_delete id ->
          let* d = Db.device_by_id id in
          (match d with
          | Some d when d.user_id = user_id -> Lwt.map (fun () -> ()) (Db.delete_device d.id) |> fun p -> Lwt.bind p (fun () -> go devices_page)
          | _ -> fail "device not found")
      | Span_stop id -> then_go (back_or list_page back) (Db.stop_span ~user_id ~id ~end_:now ~offset)
      | Span_continue id -> (
          let* sp = Db.span_by_id ~user_id id in
          match sp with
          | None -> fail (Printf.sprintf "time span with id %d does not exist" id)
          | Some sp -> then_go (back_or list_page back) (Db.create_span ~user_id ~start:now ~end_:None ~offset ~tags:sp.span_tags ~note:sp.note))
      | Span_delete id -> then_go (back_or list_page back) (Db.delete_span ~user_id id)
      | Span_start -> then_go (back_or list_page back) (Db.create_span ~user_id ~start:now ~end_:None ~offset ~tags:[] ~note:"")
      | Dashboard_delete id -> then_go dashboards_page (Db.remove_dashboard ~user_id id)
      | Range_create id ->
          then_go
            (back_or (Printf.sprintf "/dashboard/%d?edit=true" id) back)
            (Db.add_range ~user_id ~dashboard_id:id { Model.Dash.id = 0; name = "new range"; editable = true; from = "now/w"; to_ = "now/w" })
      | Entry_delete id -> then_go (back_or dashboards_page back) (Db.remove_entry ~user_id id)
      | User_delete id -> (
          if not s.user.admin then fail "permission denied"
          else
            let* u = Db.user_by_id id in
            match u with
            | None -> fail (Printf.sprintf "user with id %d does not exist" id)
            | Some u -> Lwt.bind (Db.delete_user u.id) (fun () -> go users_page))
      | Tag_delete key -> then_go tags_page (Db.delete_tag ~user_id key))

(* device/create.go (the token is shown once) and update.go *)
let device_save req ({ id; name; type_ } : A.device_save) =
  signed req (fun s ->
      match Model.device_type_of_string type_ with
      | None -> fail "unknown device type"
      | Some type_ -> (
          match id with
          | None ->
              let* d = Db.create_device ~user_id:s.user.id ~name ~type_ in
              go (App_shared.Query.with_query devices_page [ ("reveal", Ui.reveal ~user:s.user.id d.token) ])
          | Some id -> (
              let* d = Db.device_by_id id in
              match d with
              | Some d when d.user_id = s.user.id -> Lwt.bind (Db.update_device { d with name; type_ }) (fun () -> go devices_page)
              | _ -> fail "device not found")))

(* user/create.go and update.go, for admins. An empty password keeps the
   old one; a name that another user has is refused. *)
let user_save req ({ id; name; pass; admin } : A.user_save) =
  signed req (fun s ->
      if not s.user.admin then fail "permission denied"
      else
        let* taken = Db.user_by_name name in
        match id with
        | None -> (
            match taken with
            | Some _ -> fail (Printf.sprintf "user with name '%s' does already exist" name)
            | None ->
                let* _ = Db.create_user ~name ~pass:(Password.create ~strength:!Ui.pass_strength pass) ~admin in
                go users_page)
        | Some id -> (
            let* u = Db.user_by_id id in
            match (u, taken) with
            | None, _ -> fail (Printf.sprintf "user with id %d does not exist" id)
            | Some _, Some other when other.id <> id -> fail (Printf.sprintf "user with name '%s' does already exist" name)
            | Some u, _ ->
                let pass = if pass = "" then u.pass else Password.create ~strength:!Ui.pass_strength pass in
                Lwt.bind (Db.update_user { u with name; pass; admin }) (fun () -> go users_page)))

(* tag/create.go (from a tag field, back to its page) and update.go *)
let tag_save req ({ old; key; color; back } : A.tag_save) =
  signed req (fun s ->
      match old with
      | None -> then_go (back_or tags_page back) (Db.create_tag ~user_id:s.user.id ~key ~color)
      | Some old -> then_go tags_page (Db.update_tag ~user_id:s.user.id ~key:old ~new_key:key ~color))

let dashboard_save req ({ id; name } : A.dashboard_save) =
  signed req (fun s ->
      match id with
      | None -> Lwt.bind (Db.create_dashboard ~user_id:s.user.id ~name) (fun _ -> go dashboards_page)
      | Some id -> then_go dashboards_page (Db.update_dashboard ~user_id:s.user.id ~id ~name))

(* The tracker: a timer from now, or (Manual) a span from start to end. A
   time span card: a save on each change (tags and note not sent stay; an
   end before the start moves the end to 15 minutes after it, as the web
   UI), or the button pressed. On the list a save stays: the card shows it.
   So does a save of the card on the calendar that keeps the times, so the
   tag field keeps its focus and text; its event shows the new tags when
   the card closes. *)
let span_save req ({ id; tags; note; start; end_; op; back } : A.span_save) =
  signed req (fun s ->
      let user_id = s.user.id in
      let offset = Ui.offset req in
      let back = back_or list_page back in
      let with_tags ?prefill str k =
        let* r = resolve_tags s ~back ?prefill str in
        match r with `Create url -> go url | `Error m -> fail m | `Tags tags -> k tags
      in
      match id with
      | None ->
          let str = match tags with t :: _ -> t | [] -> "" in
          with_tags ~prefill:str str (fun tags ->
              let now = Unix.gettimeofday () in
              let start, end_ =
                match (time_value start ~offset ~stored:None, time_value end_ ~offset ~stored:None) with
                | Some st, Some e -> (st, Some (if e < st then st +. 900. else e))
                | _ -> (now, None)
              in
              then_go back (Db.create_span ~user_id ~start ~end_ ~offset ~tags ~note:""))
      | Some id -> (
          let now = Unix.gettimeofday () in
          match op with
          | Some "stop" -> then_go back (Db.stop_span ~user_id ~id ~end_:now ~offset)
          | Some "delete" -> then_go back (Db.delete_span ~user_id id)
          | Some "continue" -> (
              let* sp = Db.span_by_id ~user_id id in
              match sp with
              | None -> fail (Printf.sprintf "time span with id %d does not exist" id)
              | Some sp -> then_go back (Db.create_span ~user_id ~start:now ~end_:None ~offset ~tags:sp.span_tags ~note:sp.note))
          | _ -> (
              let* sp = Db.span_by_id ~user_id id in
              match sp with
              | None -> fail (Printf.sprintf "time span with id %d does not exist" id)
              | Some sp ->
                  let str = match tags with t :: _ -> t | [] -> Timespan.tags_to_string sp.span_tags in
                  with_tags str (fun tags ->
                      let start = Option.value (time_value start ~offset ~stored:(Some (sp.start_utc, sp.start_user))) ~default:sp.start_utc in
                      let end_ =
                        match (sp.end_utc, sp.end_user) with
                        | Some e, Some ew ->
                            let e = Option.value (time_value end_ ~offset ~stored:(Some (e, ew))) ~default:e in
                            Some (if e < start then start +. 900. else e)
                        | _ -> None
                      in
                      let note = match note with n :: _ -> n | [] -> sp.note in
                      let* r = Db.update_span ~user_id ~id ~start ~end_ ~offset ~tags ~note in
                      let on_calendar = String.starts_with ~prefix:"/timesheet/calendar" back in
                      let stay = back = list_page || (on_calendar && start = sp.start_utc && end_ = sp.end_utc) in
                      match r with Ok _ -> go ~stay back | Error m -> fail m))))

(* setting/usersettings.go's SetUserSettings, with the message of the
   SettingsPage's snackbar for the setting that changed. *)
let settings req ({ date_locale; theme; first_day; input_style } : A.settings) =
  signed req (fun s ->
      let old = s.settings in
      let next =
        {
          Model.date_locale = (match date_locale with Some l -> App_shared.Locale.of_string l | None -> old.date_locale);
          theme = (match theme with Some t -> Model.theme_of_string t | None -> old.theme);
          first_day = (match first_day with Some d -> Model.weekday_of_string d | None -> old.first_day);
          input_style = (match input_style with Some i -> Model.input_style_of_string i | None -> old.input_style);
        }
      in
      let changed =
        if next.date_locale <> old.date_locale then Some "date locale changed"
        else if next.theme <> old.theme then Some "theme changed"
        else if next.first_day <> old.first_day then Some "first day of the week changed"
        else if next.input_style <> old.input_style then Some "datetime input style changed"
        else None
      in
      Lwt.bind (Db.save_settings s.user.id next) (fun () ->
          go (match changed with Some m -> App_shared.Query.with_query "/user/settings" [ ("changed", m) ] | None -> "/user/settings")))

(* A range of a dashboard in edit mode: its name and bounds, saved as they
   are typed, make static / editable, and Delete. *)
let range_save req ({ id; name; from; to_; op; back } : A.range_save) =
  signed req (fun s ->
      let* ds = Db.dashboards s.user.id in
      let found =
        List.find_map
          (fun (d : Model.Dash.dashboard) -> Option.map (fun r -> (d.id, r)) (List.find_opt (fun (r : Model.Dash.named_range) -> r.id = id) d.ranges))
          ds
      in
      match found with
      | None -> fail "dashboard range does not exist"
      | Some (dashboard, r) -> (
          let back = back_or (Printf.sprintf "/dashboard/%d?edit=true" dashboard) back in
          let user_id = s.user.id in
          match op with
          | Some "delete" -> then_go back (Db.remove_range ~user_id id)
          | Some "toggle" -> then_go back (Db.update_range ~user_id { r with editable = not r.editable })
          | _ ->
              let f v d = Option.value v ~default:d in
              then_go back (Db.update_range ~user_id { r with name = f name r.name; from = f from r.from; to_ = f to_ r.to_ })))

let words str = String.split_on_char ' ' (String.map (fun c -> if c = ',' then ' ' else c) str) |> List.filter (( <> ) "")

(* The entry of the entry dialog. *)
let entry_of (e : A.entry_save) : (Model.Dash.entry, string) result =
  let pairs name str =
    List.fold_right
      (fun w acc ->
        match (acc, String.index_opt w ':') with
        | Error _, _ -> acc
        | Ok l, Some i when i > 0 && i < String.length w - 1 -> Ok ((String.sub w 0 i, String.sub w (i + 1) (String.length w - i - 1)) :: l)
        | Ok _, _ -> Error (Printf.sprintf "%s tags: '%s' must be key:value" name w))
      (words (Option.value str ~default:""))
      (Ok [])
  in
  let v o d = Option.value o ~default:d in
  match (pairs "exclude" e.exclude, pairs "include" e.include_) with
  | Error m, _ | _, Error m -> Error m
  | Ok exclude, Ok include_ -> (
      let range =
        if e.range = "global" then Option.map (fun r -> Model.Dash.Range_id r) (Option.bind e.range_id int_of_string_opt)
        else Some (Model.Dash.Range (String.trim (v e.from ""), String.trim (v e.to_ "")))
      in
      match range with
      | None -> Error "select a date range"
      | Some _ when String.trim e.title = "" -> Error "title is required"
      | Some range ->
          Ok
            {
              Model.Dash.id = v e.id 0;
              title = e.title;
              total = e.total;
              chart = Option.value (Model.Dash.chart_of_string e.type_) ~default:Model.Dash.Pie_chart;
              keys = List.map String.lowercase_ascii (words e.tags);
              interval = Option.value (Timemath.interval_of_string e.interval) ~default:Timemath.Single;
              range;
              exclude;
              include_;
              desktop = { x = v e.dx 0; y = v e.dy 0; w = v e.dw 6; h = v e.dh 6 };
              mobile = { x = v e.mx 0; y = v e.my 0; w = v e.mw 1; h = v e.mh 2 };
            })

let entry_save req (form : A.entry_save) =
  signed req (fun s ->
      let back = back_or (Printf.sprintf "/dashboard/%d?edit=true" form.dashboard) form.back in
      match entry_of form with
      | Error m -> fail m
      | Ok e -> (
          match form.id with
          | None -> then_go back (Db.add_entry ~user_id:s.user.id ~dashboard_id:form.dashboard e)
          | Some _ -> then_go back (Db.update_entry ~user_id:s.user.id e)))

let register () =
  let open Yuka.Server.Form in
  let redirect (a : A.answer) = a.go in
  implement A.act ~redirect act;
  implement A.device_save ~redirect device_save;
  implement A.user_save ~redirect user_save;
  implement A.tag_save ~redirect tag_save;
  implement A.dashboard_save ~redirect dashboard_save;
  implement A.span_save ~redirect span_save;
  implement A.settings ~redirect settings;
  implement A.range_save ~redirect range_save;
  implement A.entry_save ~redirect entry_save
