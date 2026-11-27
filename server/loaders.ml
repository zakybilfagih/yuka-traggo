(* The session of every signed-in page, else the login page. The shell
   layout takes it, and a client navigation keeps the layout only while it
   is the same, so it holds no time of last use of the device. *)
let session req =
  Yuka.Async.map
    (function
      | Some (s : Ui.session) -> Ok { s with device = { s.device with active_at = 0. } }
      | None -> Error (Yuka.Server.Redirect { location = "/user/login"; kind = `See_other }))
    (Yuka_server.to_async (Ui.find req))

(* The login page, which a signed-in user skips, as Traggo's Router.tsx. *)
let signed_out req =
  Yuka.Async.map
    (function
      | Some _ -> Error (Yuka.Server.Redirect { location = "/timesheet/list"; kind = `See_other })
      | None -> Ok ())
    (Yuka_server.to_async (Ui.find req))

(* The admin pages: Traggo's router has no /admin/users route for other users. *)
let admin req =
  Yuka.Async.map
    (function Some (s : Ui.session) when s.user.admin -> Ok () | _ -> Error Yuka.Server.Not_found)
    (Yuka_server.to_async (Ui.find req))

(* The devices of the session's user, as device/get.go. *)
let devices req =
  Yuka.Async.bind (Yuka_server.to_async (Ui.find req)) (function
    | None -> Yuka.Async.return (Error (Yuka.Server.Redirect { location = "/user/login"; kind = `See_other }))
    | Some (s : Ui.session) -> Yuka.Async.map Result.ok (Yuka_server.to_async (Traggo_core.Db.devices_of_user s.user.id)))

let users (_ : Yuka.Server.request) = Yuka.Async.map Result.ok (Yuka_server.to_async (Traggo_core.Db.users ()))

(* The user of a dialog route, [None] when it does not exist. *)
let user (_ : Yuka.Server.request) ~id = Yuka.Async.map Result.ok (Yuka_server.to_async (Traggo_core.Db.user_by_id id))

let with_session req f =
  Yuka.Async.bind (Yuka_server.to_async (Ui.find req)) (function
    | None -> Yuka.Async.return (Error (Yuka.Server.Redirect { location = "/user/login"; kind = `See_other }))
    | Some (s : Ui.session) -> Yuka.Async.map Result.ok (Yuka_server.to_async (f s)))

(* tag/get.go *)
let tags req = with_session req (fun s -> Traggo_core.Db.tags_of_user s.user.id)

(* The tag of a dialog route, [None] when the user has none with this key. *)
let tag req ~key = with_session req (fun s -> Traggo_core.Db.tag_by_key ~user_id:s.user.id key)

(* The list page: the tags, the running timers, and [pages] of 30 done
   spans (?pages=, which the "more" link raises), as DoneTrackers loads them. *)
type timesheet = {
  tag_defs : Traggo_core.Model.tag list;
  timers : Traggo_core.Model.time_span list;
  spans : Traggo_core.Model.time_span list;
  offset : int;
  now : float;
}

let page_size = 30

let timesheet req =
  let pages =
    match Option.bind (Yuka.Server.Request.query_param req "pages") int_of_string_opt with Some n when n > 0 -> n | _ -> 1
  in
  let offset = Ui.offset req in
  with_session req (fun s ->
      let open Traggo_core in
      Lwt.bind (Db.tags_of_user s.user.id) (fun tag_defs ->
          Lwt.bind (Db.timers s.user.id) (fun timers ->
              Lwt.map
                (fun spans -> { tag_defs; timers; spans; offset; now = Unix.gettimeofday () })
                (Db.done_spans ~user_id:s.user.id ~limit:(pages * page_size) ~offset:0))))

(* The calendar page (CalendarPage.tsx): the spans of the days shown, which
   overlap them in the wall clock, the running timers (its Trackers query,
   for the START event), and the span opened with ?span=. *)
type calendar = {
  tag_defs : Traggo_core.Model.tag list;
  spans : Traggo_core.Model.time_span list;
  has_timer : bool;
  selected : Traggo_core.Model.time_span option;
  view : Traggo_core.Calendar.view;
  date : int;  (** The current date, a day. *)
  days : int list;
  length : int;  (** Days the prev and next buttons move. *)
  offset : int;
  now : float;
}

let calendar req =
  let open Traggo_core in
  let q = Yuka.Server.Request.query_param req in
  let offset = Ui.offset req in
  let now = Unix.gettimeofday () in
  let today = Calendar.day (now +. Float.of_int offset) in
  let view = Calendar.view_of_string (q "view") in
  let date = Option.value (Option.bind (q "date") Calendar.date_of_string) ~default:today in
  let span = Option.bind (q "span") int_of_string_opt in
  with_session req (fun s ->
      (* FullCalendar's firstDay is moment's, which the setting sets. *)
      let days, length = Calendar.days ~view ~first_day:s.settings.first_day date in
      let from = Calendar.day_start (List.hd days) and to_ = Calendar.day_start (List.nth days (List.length days - 1) + 1) in
      Lwt.bind (Db.tags_of_user s.user.id) (fun tag_defs ->
          Lwt.bind (Db.spans_between ~user_id:s.user.id ~from ~to_) (fun spans ->
              Lwt.bind (Db.timers s.user.id) (fun timers ->
                  Lwt.map
                    (fun selected ->
                      { tag_defs; spans; has_timer = timers <> []; selected; view; date; days; length; offset; now })
                    (match span with Some id -> Db.span_by_id ~user_id:s.user.id id | None -> Lwt.return None)))))

(* Dashboards *)

let dashboards req = with_session req (fun s -> Traggo_core.Db.dashboards s.user.id)

(* The dashboard of a dialog route, [None] when the user has none with this id. *)
let dashboard_of req ~id = with_session req (fun s -> Traggo_core.Db.dashboard ~user_id:s.user.id id)

(** An entry as DashboardEntry.tsx shows it: the bounds of its range (its
    own, or the named range's, which an editable range's ?from-ID= and
    ?to-ID= override), and the statistics, or the error. *)
type card = {
  entry : Traggo_core.Model.Dash.entry;
  from : string;
  to_ : string;
  stats : ((Traggo_core.Timemath.t * Traggo_core.Timemath.t * Traggo_core.Db.stat list) list, string) result;
}

type dashboard = {
  board : Traggo_core.Model.Dash.dashboard option;
  cards : card list;
  overrides : (int * (string * string)) list;  (** The editable ranges' bounds of the URL. *)
}

let dashboard req ~id =
  let open Traggo_core in
  let q = Yuka.Server.Request.query_param req in
  let editing = q "edit" = Some "true" in
  let offset = Ui.offset req in
  with_session req (fun s ->
      Lwt.bind (Db.dashboard ~user_id:s.user.id id) (function
        | None -> Lwt.return { board = None; cards = []; overrides = [] }
        | Some (d : Model.Dash.dashboard) ->
            let overrides =
              if editing then []
              else
                List.filter_map
                  (fun (r : Model.Dash.named_range) ->
                    if not r.editable then None
                    else
                      let get k d = match q (Printf.sprintf "%s-%d" k r.id) with Some v when v <> "" -> v | _ -> d in
                      Some (r.id, (get "from" r.from, get "to" r.to_)))
                  d.ranges
            in
            (* moment().startOf('hour') in the browser's zone, as the wall clock. *)
            let wall = Unix.gettimeofday () +. Float.of_int offset in
            let now = Timemath.of_wall_seconds (Float.of_int (int_of_float wall / 3600 * 3600)) in
            let last = (s.settings.first_day + 6) mod 7 in
            Lwt.map
              (fun cards -> { board = Some d; cards; overrides })
              (Lwt_list.map_s
                 (fun (e : Model.Dash.entry) ->
                   let from, to_ =
                     match e.range with
                     | Range (f, t) -> (f, t)
                     | Range_id rid -> (
                         match List.assoc_opt rid overrides with
                         | Some b -> b
                         | None -> (
                             match List.find_opt (fun (r : Model.Dash.named_range) -> r.id = rid) d.ranges with
                             | Some r -> (r.from, r.to_)
                             | None -> ("", "")))
                   in
                   match Timemath.parse_range ~now ~from ~to_ e.interval ~start_of:s.settings.first_day ~end_of:last with
                   | Error m -> Lwt.return { entry = e; from; to_; stats = Error m }
                   | Ok ranges ->
                       Lwt.map
                         (fun stats -> { entry = e; from; to_; stats })
                         (Db.stats ~user_id:s.user.id ~ranges ~keys:e.keys ~include_:e.include_ ~exclude:e.exclude))
                 d.entries)))

(** The entry dialogs: the dashboard, and the tags the fields suggest. *)
type entry_form = { form_board : Traggo_core.Model.Dash.dashboard option; form_tags : Traggo_core.Model.tag list }

let entry_form_of req ~id =
  with_session req (fun s ->
      let open Traggo_core in
      Lwt.bind (Db.dashboard ~user_id:s.user.id id) (fun form_board ->
          Lwt.map (fun form_tags -> { form_board; form_tags }) (Db.tags_of_user s.user.id)))

let entry_form_new req ~id = entry_form_of req ~id
let entry_form_edit req ~id ~entry:_ = entry_form_of req ~id
