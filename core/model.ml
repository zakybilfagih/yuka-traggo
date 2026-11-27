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

(** A user's settings (model/setting.go), as setting/get.go and
    usersettings.go read them: [first_day] 0 for Sunday. *)
type input_style = Fancy | Native

type settings = { theme : string; date_locale : App_shared.Locale.t; first_day : int; input_style : input_style }

(* The order of Traggo's GraphQL enums, which its selects list. *)
let themes = [ "GruvboxDark"; "GruvboxLight"; "MaterialDark"; "MaterialLight" ]
let weekdays = [| "Sunday"; "Monday"; "Tuesday"; "Wednesday"; "Thursday"; "Friday"; "Saturday" |]

(** setting/get.go's defaults, for a user without a row. *)
let default_settings = { theme = "GruvboxDark"; date_locale = App_shared.Locale.American; first_day = 1; input_style = Fancy }

let theme_of_string s = if List.mem s themes then s else "GruvboxDark"

(** FirstDayOfTheWeekTimeWeekday: a name not in its map is Go's zero weekday, Sunday. *)
let weekday_of_string s =
  let rec go i = if i = 7 then 0 else if weekdays.(i) = s then i else go (i + 1) in
  go 0

let input_style_of_string = function "Native" -> Native | _ -> Fancy
let input_style_to_string = function Native -> "Native" | Fancy -> "Fancy"

let dark_theme t = not (String.ends_with ~suffix:"Light" t)


(* Dashboards, in their own module so that their [id] and [name] fields do
   not shadow those of the records above. *)
module Dash = struct
  (** Dashboards (model/dashboard.go). A position is the grid cell of an
      entry: [w] and [h] in columns and rows, [x] and [y] its top left. *)
  type pos = { w : int; h : int; x : int; y : int }

  type chart = Pie_chart | Bar_chart | Stacked_bar_chart | Line_chart | Horizontal_table | Vertical_table

  (* In the order of the entry form's select. *)
  let charts = [ Pie_chart; Bar_chart; Stacked_bar_chart; Line_chart; Vertical_table; Horizontal_table ]

  let chart_to_string = function
    | Pie_chart -> "piechart"
    | Bar_chart -> "barchart"
    | Stacked_bar_chart -> "stackedbarchart"
    | Line_chart -> "linechart"
    | Horizontal_table -> "horizontaltable"
    | Vertical_table -> "verticaltable"

  let chart_of_string s = List.find_opt (fun c -> chart_to_string c = s) charts

  (* The GraphQL enum's values, which the entry form lists. *)
  let chart_label = function
    | Pie_chart -> "PieChart"
    | Bar_chart -> "BarChart"
    | Stacked_bar_chart -> "StackedBarChart"
    | Line_chart -> "LineChart"
    | Horizontal_table -> "HorizontalTable"
    | Vertical_table -> "VerticalTable"

  (** A named range of a dashboard; an editable one shows its bounds as
      inputs on the dashboard. *)
  type named_range = { id : int; name : string; editable : bool; from : string; to_ : string }

  (** An entry's range: a named range of its dashboard, or its own. *)
  type entry_range = Range_id of int | Range of string * string

  type entry = {
    id : int;
    title : string;
    total : bool;
    chart : chart;
    keys : string list;
    interval : Timemath.interval;
    range : entry_range;
    exclude : (string * string) list;
    include_ : (string * string) list;
    mobile : pos;
    desktop : pos;
  }

  type dashboard = { id : int; name : string; ranges : named_range list; entries : entry list }

  (** convert/position.go's enhancePos: the least size of an entry. *)
  let min_pos ~mobile = if mobile then { w = 1; h = 2; x = 0; y = 0 } else { w = 2; h = 3; x = 0; y = 0 }

  let enhance_pos ~mobile p =
    let m = min_pos ~mobile in
    { p with w = max p.w m.w; h = max p.h m.h }

  (** As encoding/json writes internalDashboardPositionV1. *)
  let pos_to_json p = Printf.sprintf {|{"Version":"v1","w":%d,"h":%d,"x":%d,"y":%d}|} p.w p.h p.x p.y

  (** Where react-grid-layout shows the entries (compactType null): each in
      the grid's [cols], in order, moved below any earlier one it overlaps. *)
  let layout ~cols positions =
    let overlaps a b = a.x < b.x + b.w && b.x < a.x + a.w && a.y < b.y + b.h && b.y < a.y + a.h in
    let placed =
      List.fold_left
        (fun placed p ->
          let w = min p.w cols in
          let p = { p with w; x = max 0 (if p.x + w > cols then cols - w else p.x); y = max 0 p.y } in
          let rec settle p = match List.find_opt (overlaps p) placed with Some c -> settle { p with y = c.y + c.h } | None -> p in
          settle p :: placed)
        [] positions
    in
    List.rev placed

  let pos_of_json s =
    let zero = { w = 0; h = 0; x = 0; y = 0 } in
    match Yojson.Safe.from_string s with
    | `Assoc l ->
        let get k = match List.assoc_opt k l with Some (`Int n) -> n | _ -> 0 in
        { w = get "w"; h = get "h"; x = get "x"; y = get "y" }
    | _ -> zero
    | exception _ -> zero
end
