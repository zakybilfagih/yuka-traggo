(* Traggo v0.8.3's model/ as records, one per table, added stage by stage. *)

(** [pass]: the bcrypt hash, a blob, as Go's []byte. *)
type user = { id : int; name : string; pass : string; admin : bool }

(** A signed-in browser or API client (model/device.go). [token] is its
    secret; [created_at] and [active_at] are Unix seconds. *)
type device = {
  id : int;
  token : string;
  name : string;
  user_id : int;
  created_at : float;
  type_ : device_type;
  active_at : float;
}

and device_type = Short_expiry | Long_expiry | No_expiry

let device_type_to_string = function Short_expiry -> "ShortExpiry" | Long_expiry -> "LongExpiry" | No_expiry -> "NoExpiry"

let device_type_of_string = function
  | "ShortExpiry" -> Some Short_expiry
  | "LongExpiry" -> Some Long_expiry
  | "NoExpiry" -> Some No_expiry
  | _ -> None

(** DeviceType.Seconds: how long a device stays signed in without use, and
    the max-age of its cookie. *)
let device_seconds = function Short_expiry -> 60 * 60 | Long_expiry -> 60 * 60 * 24 * 30 | No_expiry -> 60 * 60 * 24 * 365

(** Whether the device is past its expiry, as auth/cleanup.go's query: a
    ShortExpiry or LongExpiry device unused for its seconds. A NoExpiry
    device never expires. *)
let device_expired ~now (d : device) =
  match d.type_ with
  | No_expiry -> false
  | t -> d.active_at < now -. Float.of_int (device_seconds t)

(** A tag definition (model/tagdefinition.go). [usages]: how many tags of
    the user's time spans have this key, as tag/get.go counts them. *)
type tag = { key : string; color : string; usages : int }

(** A time span (model/timespan.go). Times are Unix seconds. [start_user]
    and [end_user] are the wall clock of the user when it was saved, stored
    as if UTC; [offset] is that zone's offset in seconds. A span without an
    end is a running timer. *)
type time_span = {
  id : int;
  start_utc : float;
  end_utc : float option;
  start_user : float;
  end_user : float option;
  offset : int;
  note : string;
  span_tags : (string * string) list;
}
