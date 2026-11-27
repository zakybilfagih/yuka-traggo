(* The web UI session, as Traggo's: a device made at sign-in, whose token
   is in the traggo cookie (auth/middleware.go). Here the cookie is signed
   with YUKA_SECRET (Yuka_server.Signed_cookie), so it cannot be forged
   even when tokens leak; the devices table still decides whether the
   token is valid, so deleting the device signs the browser out. *)

open Traggo_core

let ( let* ) = Lwt.bind
let cookie_name = "traggo"

(** Set by server/main.ml, before the first request. *)
let sessions : Yuka_server.sessions option ref = ref None

let secure = ref false
let the_sessions () = match !sessions with Some s -> s | None -> failwith "Ui.sessions: not set"

(** [theme]: the Traggo theme, GruvboxDark until settings (stage 7). *)
type session = { user : Model.user; device : Model.device; theme : string }

let token req = Yuka_server.Signed_cookie.get (the_sessions ()) req cookie_name

(** The session of the request, or [None]. *)
let find req =
  match token req with
  | None | Some "" -> Lwt.return None
  | Some token -> (
      let* d = Db.device_by_token token in
      match d with
      | None -> Lwt.return None
      | Some device -> (
          let* u = Db.user_by_id device.user_id in
          match u with None -> Lwt.return None | Some user -> Lwt.return (Some { user; device; theme = "GruvboxDark" })))

let set_cookie token ~max_age =
  Yuka_server.Signed_cookie.set (the_sessions ()) ~secure:!secure ~same_site:`Lax ~max_age cookie_name token

(* Answers *)

let redirect ?(headers = []) location =
  Yuka.Server.response ~status:303 ~headers:(("location", location) :: headers) (Yuka.Server.String "")

let form req =
  Yuka.Async.map
    (function Ok body -> Uri.query_of_encoded body |> List.map (fun (k, v) -> (k, String.concat "," v)) | Error `Too_large -> [])
    (Yuka.Server.Request.body req ~limit:65536)

let field fields name = Option.value (List.assoc_opt name fields) ~default:""
let lwt p = Yuka.Async.bind (Yuka_server.to_async p) Fun.id

(** Runs [f] with the session and the posted fields; without a session,
    to the login page. *)
let posted req f =
  Yuka.Async.bind (Yuka_server.to_async (find req)) (function
    | None -> redirect "/user/login"
    | Some s -> Yuka.Async.bind (form req) (fun fields -> f s fields))
