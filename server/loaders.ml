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
