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
