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

(** TRAGGO_PASS_STRENGTH, set by server/main.ml. *)
let pass_strength = ref 10
let the_sessions () = match !sessions with Some s -> s | None -> failwith "Ui.sessions: not set"

(** [settings]: the user's (setting/get.go), and [dashboards], the (id,
    name) the drawer lists, read with each request. *)
type session = { user : Model.user; device : Model.device; settings : Model.settings; dashboards : (int * string) list }

let token req = Yuka_server.Signed_cookie.get (the_sessions ()) req cookie_name

(** The session of the request, or [None]. *)
let find req =
  match token req with
  | None | Some "" -> Lwt.return None
  | Some token -> (
      let* d = Db.device_by_token token in
      match d with
      | None -> Lwt.return None
      | Some device when Model.device_expired ~now:(Unix.gettimeofday ()) device ->
          (* Expired, but not yet removed by the cleanup: as gone. *)
          let* () = Db.delete_device device.id in
          Lwt.return None
      | Some device -> (
          (* auth/middleware.go: active_at moves on when older than 5 minutes. *)
          let now = Unix.gettimeofday () in
          let* device =
            if device.active_at < now -. 300. then
              Lwt.map (fun () -> { device with active_at = now }) (Db.touch_device device.id ~now)
            else Lwt.return device
          in
          let* u = Db.user_by_id device.user_id in
          match u with
          | None -> Lwt.return None
          | Some user ->
              let* settings = Db.settings user.id in
              let* dashboards = Db.dashboard_names user.id in
              Lwt.return (Some { user; device; settings; dashboards })))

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

(** A path with ?alert=, the message of a refused form. *)
let with_alert path message = App_shared.Query.with_query path [ ("alert", message) ]

(** Runs [f] with the session and the posted fields; without a session,
    to the login page. *)
let posted req f =
  Yuka.Async.bind (Yuka_server.to_async (find req)) (function
    | None -> redirect "/user/login"
    | Some s -> Yuka.Async.bind (form req) (fun fields -> f s fields))

(* Tokens of created devices, shown once (AddDeviceDialog's "Device
   Created"): kept two minutes for their user, under a random key in the
   redirect URL, so the token never is in a URL or a log. *)
let reveals : (string, int * string * float) Hashtbl.t = Hashtbl.create 8

let reveal ~user token =
  let now = Unix.gettimeofday () in
  Hashtbl.filter_map_inplace (fun _ ((_, _, t) as v) -> if t > now then Some v else None) reveals;
  let key = Db.random_token () in
  Hashtbl.replace reveals key (user, token, now +. 120.);
  key

let revealed (s : session) = function
  | None -> None
  | Some key -> (
      match Hashtbl.find_opt reveals key with
      | Some (user, token, until) when user = s.user.id && until > Unix.gettimeofday () -> Some token
      | _ -> None)

(** As [posted], for an admin only (auth/hasrole.go's ADMIN role): other
    users get 403, as Traggo's "permission denied". *)
let posted_admin req f =
  posted req (fun s fields -> if s.user.admin then f s fields else Yuka.Server.text ~status:403 "permission denied")

(** A local path to go back to, never another site. *)
let safe_next = function
  | Some n when String.length n > 0 && n.[0] = '/' && not (String.length n > 1 && (n.[1] = '/' || n.[1] = '\\')) -> n
  | _ -> "/"

(* The user's zone offset in seconds: the traggo-offset cookie, which the
   page's script sets from the browser (client/main.ml); without it, the
   server's zone. Traggo takes it from the browser with each request. *)
let offset_cookie = "traggo-offset"

let server_offset t =
  let l, _ = Unix.mktime (Unix.localtime t) and g, _ = Unix.mktime (Unix.gmtime t) in
  int_of_float (l -. g)

let offset req =
  match Option.bind (Yuka.Server.Request.cookie req offset_cookie) int_of_string_opt with
  | Some o when abs o <= 14 * 3600 -> o
  | _ -> server_offset (Unix.gettimeofday ())

(** The answer to a form: a redirect, or, for the autosave of a time span
    (client/main.ml, header yuka-autosave), the location as text. *)
let go req location =
  if Yuka.Server.Request.header req "yuka-autosave" = Some "1" then Yuka.Server.text location else redirect location
