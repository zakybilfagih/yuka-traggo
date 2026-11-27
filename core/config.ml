(* Configuration as Traggo v0.8.3's config/config.go: TRAGGO_* environment
   variables, which the files below may set. As godotenv.Load, a file never
   overrides a variable that is already set, so the first file to set a
   variable wins. Traggo reads the relative files next to its executable;
   here they are in the working directory. *)

type log_level = [ `Trace | `Debug | `Info | `Warn | `Error | `Fatal | `Panic | `Disabled ]

type t = {
  port : int;
  log_level : log_level;
  default_user_name : string;
  default_user_pass : string;
  pass_strength : int;
  database_dialect : string;
  database_connection : string;
}

let files =
  [ ".env.development.local"; ".env.development"; ".env.local"; ".env" ]
  @ (match Sys.getenv_opt "HOME" with Some h -> [ Filename.concat h ".config/traggo/server.ini" ] | None -> [])
  @ [ "/etc/traggo/server.ini" ]

let unquote v =
  let n = String.length v in
  if n >= 2 && ((v.[0] = '"' && v.[n - 1] = '"') || (v.[0] = '\'' && v.[n - 1] = '\'')) then String.sub v 1 (n - 2)
  else
    (* An unquoted value ends at an inline comment, as in godotenv. *)
    match String.index_opt v '#' with Some i when i > 0 && v.[i - 1] = ' ' -> String.trim (String.sub v 0 i) | _ -> v

(** The KEY=VALUE lines of a dotenv file: blank lines and # comments are
    skipped, and an [export ] prefix is allowed. *)
let parse_dotenv text =
  List.filter_map
    (fun line ->
      let line = String.trim line in
      let line = if String.starts_with ~prefix:"export " line then String.trim (String.sub line 7 (String.length line - 7)) else line in
      if line = "" || line.[0] = '#' then None
      else
        match String.index_opt line '=' with
        | None -> None
        | Some i ->
            let key = String.trim (String.sub line 0 i) in
            let value = String.trim (String.sub line (i + 1) (String.length line - i - 1)) in
            Some (key, unquote value))
    (String.split_on_char '\n' text)

let load_file file =
  if Sys.file_exists file then
    List.iter
      (fun (k, v) -> if Sys.getenv_opt k = None then Unix.putenv k v)
      (parse_dotenv (In_channel.with_open_bin file In_channel.input_all))

(* zerolog.ParseLevel; Traggo falls back to info for an unknown level. *)
let log_level_of_string : string -> log_level = function
  | "trace" -> `Trace
  | "debug" -> `Debug
  | "warn" -> `Warn
  | "error" -> `Error
  | "fatal" -> `Fatal
  | "panic" -> `Panic
  | "disabled" -> `Disabled
  | _ -> `Info

(** The configuration from the environment, after loading the files; an
    [Error] for a value Traggo would refuse too. *)
let get ?(files = files) () =
  List.iter load_file files;
  let str name default = match Sys.getenv_opt ("TRAGGO_" ^ name) with Some v -> v | None -> default in
  let int name default =
    let v = str name (string_of_int default) in
    match int_of_string_opt (String.trim v) with
    | Some n -> Ok n
    | None -> Error (Printf.sprintf "cannot parse env params: TRAGGO_%s: %S is not an integer" name v)
  in
  match (int "PORT" 3030, int "PASS_STRENGTH" 10) with
  | (Error e, _) | (_, Error e) -> Error e
  | Ok port, Ok pass_strength ->
      let database_dialect = str "DATABASE_DIALECT" "sqlite3" in
      if database_dialect <> "sqlite3" then
        Error (Printf.sprintf "TRAGGO_DATABASE_DIALECT=%s: only sqlite3 is supported" database_dialect)
      else
        Ok
          {
            port;
            log_level = log_level_of_string (String.lowercase_ascii (str "LOG_LEVEL" "info"));
            default_user_name = str "DEFAULT_USER_NAME" "admin";
            default_user_pass = str "DEFAULT_USER_PASS" "admin";
            pass_strength;
            database_dialect;
            database_connection = str "DATABASE_CONNECTION" "data/traggo.db";
          }
