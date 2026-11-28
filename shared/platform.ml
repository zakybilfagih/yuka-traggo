(* What the islands need from the browser and Yuka does not give. The
   browser sets these in client/main.ml; the server sets [now]. *)

(** Seconds since the epoch. *)
let now : (unit -> float) ref = ref (fun () -> 0.)

(** [every ms f] calls [f] every [ms] milliseconds and gives the function that stops it. *)
let every : (int -> (unit -> unit) -> unit -> unit) ref = ref (fun _ _ () -> ())

(** [changed id] fires a bubbling change event on the element with this id,
    after the current update, so an autosave form sees a new hidden value. *)
let changed : (string -> unit) ref = ref (fun _ -> ())

(** [calendar save] makes the calendar of the page draggable (create,
    move, resize), and restores its scroll; [save id start end_] saves a
    drag: span [id] gets the local datetimes [start] and [end_], or a new
    span when [id] is 0. Gives the function that stops it. *)
let calendar : ((int -> string -> string -> unit) -> unit -> unit) ref = ref (fun _ () -> ())

(** The position of a pointer event in the clock of a date picker (the
    element of class picker-clock around its target), in CSS pixels from
    its top left corner. *)
let clock_point : (Yuka.Event.t -> float * float) ref = ref (fun _ -> (0., 0.))

(** [capture e] sends the next pointer events to the target of [e], also
    outside it, until the pointer goes up. *)
let capture : (Yuka.Event.t -> unit) ref = ref (fun _ -> ())

(** [submit id] submits the form of the element with this id. *)
let submit : (string -> unit) ref = ref (fun _ -> ())

(** The path of the page, without its query. *)
let pathname : (unit -> string) ref = ref (fun () -> "")
