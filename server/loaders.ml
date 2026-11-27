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
