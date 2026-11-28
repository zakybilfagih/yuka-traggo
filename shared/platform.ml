(* What the islands need from the browser and Yuka does not give. The
   browser sets these in client/main.ml; the server sets [now]. *)

(** Seconds since the epoch. *)
let now : (unit -> float) ref = ref (fun () -> 0.)

(** [every ms f] calls [f] every [ms] milliseconds and gives the function that stops it. *)
let every : (int -> (unit -> unit) -> unit -> unit) ref = ref (fun _ _ () -> ())

(** [changed id] fires a bubbling change event on the element with this id,
    after the current update, so an autosave form sees a new hidden value. *)
let changed : (string -> unit) ref = ref (fun _ -> ())

(** [calendar back go] makes the calendar of the page draggable (create,
    move, resize), and restores its scroll; [back] is the URL of the page,
    [go] navigates to the page that a save answers. Gives the function that
    stops it. *)
let calendar : (string -> (string -> unit) -> unit -> unit) ref = ref (fun _ _ () -> ())

(** [submit id] submits the form of the element with this id. *)
let submit : (string -> unit) ref = ref (fun _ -> ())

(** The path of the page, without its query. *)
let pathname : (unit -> string) ref = ref (fun () -> "")
