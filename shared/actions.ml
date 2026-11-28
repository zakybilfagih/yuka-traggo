(** timespan/suggestvalue.go: up to 10 values used with the key [k] that
    contain [q]; the input is [[k; q]]. *)
let suggest_values =
  Yuka.Action.query ~name:"suggest_values" ~input:(Yuka.Codec.list Yuka.Codec.string) ~output:(Yuka.Codec.list Yuka.Codec.string)

(* The forms of the web UI (Yuka.Form): each posts with no JavaScript (303)
   and, in the browser, through its action with no page load (the
   Post_form island). Each answers where to go: [stay] when the page shows
   the change already (the autosave of a time span on the list). *)

type answer = { go : string; stay : bool } [@@deriving codec]

(** What a form of one button does: the hidden [target] field. *)
module Target = struct
  type t =
    | Device_delete of int
    | Span_stop of int
    | Span_continue of int
    | Span_delete of int
    | Span_start  (** A timer from now, without tags (the calendar's START). *)
    | Dashboard_delete of int
    | Range_create of int  (** Of the dashboard. *)
    | Entry_delete of int
    | User_delete of int
    | Tag_delete of string

  let to_string = function
    | Device_delete id -> "device-delete:" ^ Int.to_string id
    | Span_stop id -> "span-stop:" ^ Int.to_string id
    | Span_continue id -> "span-continue:" ^ Int.to_string id
    | Span_delete id -> "span-delete:" ^ Int.to_string id
    | Span_start -> "span-start:"
    | Dashboard_delete id -> "dashboard-delete:" ^ Int.to_string id
    | Range_create id -> "range-create:" ^ Int.to_string id
    | Entry_delete id -> "entry-delete:" ^ Int.to_string id
    | User_delete id -> "user-delete:" ^ Int.to_string id
    | Tag_delete key -> "tag-delete:" ^ key

  let of_string s =
    match String.index_opt s ':' with
    | None -> None
    | Some i -> (
        let kind = String.sub s 0 i and rest = String.sub s (i + 1) (String.length s - i - 1) in
        let id f = Option.map f (int_of_string_opt rest) in
        match kind with
        | "device-delete" -> id (fun n -> Device_delete n)
        | "span-stop" -> id (fun n -> Span_stop n)
        | "span-continue" -> id (fun n -> Span_continue n)
        | "span-delete" -> id (fun n -> Span_delete n)
        | "span-start" -> Some Span_start
        | "dashboard-delete" -> id (fun n -> Dashboard_delete n)
        | "range-create" -> id (fun n -> Range_create n)
        | "entry-delete" -> id (fun n -> Entry_delete n)
        | "user-delete" -> id (fun n -> User_delete n)
        | "tag-delete" when rest <> "" -> Some (Tag_delete rest)
        | _ -> None)
end

(** [back]: the page to go back to, when it is not the form's own. *)
type act = { target : Target.t; back : string option } [@@deriving form]

let act = Yuka.Form.action ~name:"act" ~fields:act_form ~output:answer_codec

(** [id]: [None] to create. *)
type device_save = { id : int option; name : string; type_ : string } [@@deriving form]

let device_save = Yuka.Form.action ~name:"device_save" ~fields:device_save_form ~output:answer_codec

type user_save = { id : int option; name : string; pass : string; admin : bool } [@@deriving form]

let user_save = Yuka.Form.action ~name:"user_save" ~fields:user_save_form ~output:answer_codec

(** [old]: the key of the tag to change, [None] to create. *)
type tag_save = { old : string option; key : string; color : string; back : string option } [@@deriving form]

let tag_save = Yuka.Form.action ~name:"tag_save" ~fields:tag_save_form ~output:answer_codec

type dashboard_save = { id : int option; name : string } [@@deriving form]

let dashboard_save = Yuka.Form.action ~name:"dashboard_save" ~fields:dashboard_save_form ~output:answer_codec

(** The tracker ([id] [None]) and a time span card. Absent fields keep
    the span's. [tags] and [note] are lists so that an empty field
    (no tags, no note) differs from an absent one: [Form.option] reads
    both as [None]. [op] is the button pressed: [stop], [continue], [delete];
    none is a save (the autosave on each change). *)
type span_save = {
  id : int option;
  tags : string list;
  note : string list;
  start : string option;
  end_ : string option;
  op : string option;
  back : string option;
}
[@@deriving form]

let span_save = Yuka.Form.action ~name:"span_save" ~fields:span_save_form ~output:answer_codec

type settings = { date_locale : string option; theme : string option; first_day : string option; input_style : string option }
[@@deriving form]

let settings = Yuka.Form.action ~name:"settings" ~fields:settings_form ~output:answer_codec

(** A range of a dashboard in edit mode; [op]: [delete] or [toggle] (make
    static / editable), none a save. *)
type range_save = { id : int; name : string option; from : string option; to_ : string option; op : string option; back : string option }
[@@deriving form]

let range_save = Yuka.Form.action ~name:"range_save" ~fields:range_save_form ~output:answer_codec

(** The entry dialog; [id] [None] to add to [dashboard]. [range]: [global]
    or [static]. Tags are keys, exclude and include key:value pairs, apart
    by spaces or commas. The position is d (desktop) and m (mobile) x y w h.
    The posted names are the field names: type_, to_, include_. *)
type entry_save = {
  id : int option;
  dashboard : int;
  title : string;
  type_ : string;
  interval : string;
  range : string;
  from : string option;
  to_ : string option;
  range_id : string option;
  total : bool;
  tags : string;
  exclude : string option;
  include_ : string option;
  dx : int option;
  dy : int option;
  dw : int option;
  dh : int option;
  mx : int option;
  my : int option;
  mw : int option;
  mh : int option;
  back : string option;
}
[@@deriving form]

let entry_save = Yuka.Form.action ~name:"entry_save" ~fields:entry_save_form ~output:answer_codec
