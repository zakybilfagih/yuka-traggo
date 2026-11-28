(* Traggo on Yuka. Configuration as Traggo's (TRAGGO_* and .env, see
   core/config.ml), plus YUKA_SECRET, which signs the session cookie and the
   CSRF tokens, and YUKA_SECURE=1, which makes the cookies secure for a site
   behind HTTPS. As Traggo, it listens on every interface. *)

open Traggo_core

let read file = In_channel.with_open_bin file In_channel.input_all
let ( let* ) = Lwt.bind

let fatal message =
  prerr_endline message;
  exit 1

let () =
  let config = match Config.get () with Ok c -> c | Error m -> fatal m in
  let secret =
    match Sys.getenv_opt "YUKA_SECRET" with
    | Some s when String.length s >= 32 -> s
    | _ -> fatal "set YUKA_SECRET (at least 32 bytes), for example: export YUKA_SECRET=\"$(openssl rand -hex 32)\""
  in
  Mirage_crypto_rng_unix.use_default ();
  let root = Option.value (Sys.getenv_opt "YUKA_ROOT") ~default:"." in
  let file path = Filename.concat root path in
  let dev = Sys.getenv_opt "YUKA_DEV" = Some "1" in
  let dir = file "_build/default/client/out" in
  let manifest = read (file "_build/default/client/yuka_islands.json") in
  let metafile = file "dist/meta.json" in
  let assets =
    match
      (* `make bundle` writes the esbuild bundle and its metafile in dist/;
         without them, and in dev, serve the module tree. *)
      if (not dev) && Sys.file_exists metafile then
        Yuka.Server.bundle ~dir:(file "dist/client") ~entry:"bundle/main.js" ~manifest ~metafile:(read metafile)
      else
        Yuka.Server.modules ~dir ~entry:"client/main.js" ~manifest
          ~packages:(Array.to_list (Sys.readdir (Filename.concat dir "node_modules")))
          ~digest:(Yuka.Server.tree_digest dir)
    with
    | Ok assets -> assets
    | Error message -> fatal message
  in
  let yuka_config =
    (* The stylesheet: in dev from static/, so an edit shows without a
       restart; else at a name with a hash of its text, which Yuka serves
       as immutable: dist/style.css, which `make bundle` minifies, or
       static/style.css. *)
    if dev then Yuka.Server.config ~assets ~public:[ ("/static", file "static") ] ~styles:[ "/static/style.css" ] ~dev ()
    else
      let css = read (file (if Sys.file_exists (file "dist/style.css") then "dist/style.css" else "static/style.css")) in
      let name = "style-" ^ String.sub (Digest.to_hex (Digest.string css)) 0 12 ^ ".css" in
      Yuka.Server.config ~assets ~css:[ (name, css) ] ~styles:[ "/_yuka/css/" ^ name ] ~dev ()
  in
  Ui.secure := Sys.getenv_opt "YUKA_SECURE" = Some "1";
  let sessions = Yuka_server.sessions ~secure:!Ui.secure ~secret () in
  Ui.sessions := Some sessions;
  Ui.pass_strength := config.pass_strength;
  App_shared.Platform.now := Unix.gettimeofday;
  Handlers.register ();
  let handler = Yuka_server.handler ~sessions yuka_config Yuka_routes.app in
  Lwt_main.run
    (let* () = Db.connect config.database_connection in
     let* created =
       Db.create_default_user ~name:config.default_user_name ~pass:config.default_user_pass
         ~strength:config.pass_strength
     in
     if created then prerr_endline "Creating default user.";
     (* auth/cleanup.go, every 10 minutes as main.go's initCleanUp. *)
     let rec cleanup () =
       let* () = Lwt_unix.sleep 600. in
       let* _ = Lwt.catch (fun () -> Db.delete_expired ~now:(Unix.gettimeofday ())) (fun e ->
           prerr_endline ("cleanup: " ^ Printexc.to_string e);
           Lwt.return 0) in
       cleanup ()
     in
     Lwt.async cleanup;
     Yuka_server.serve ~interface:"0.0.0.0" ~port:config.port
       ~listening:(fun p -> Printf.eprintf "traggo-yuka listening on port %d\n%!" p)
       handler)
