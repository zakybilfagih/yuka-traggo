(* The changes of the timesheet list that its buttons show at once, before
   the server answers: Start and Continue add a running timer, Stop moves a
   timer to today's spans, Delete removes a span. The span forms (Post_form)
   add a change when they submit through [run], and remove it when the save
   fails. A change that succeeded stays until the page that follows it
   shows: Pending_cards leaves out the changes that had succeeded when it
   started, and then drops them. Only the browser writes this State. *)

type change =
  | Started of { tags : string; note : string; at : float }
      (** [at]: UTC seconds. [note]: Continue copies the span's. *)
  | Stopped of { id : int; tags : string; note : string; start : string; at : float }
      (** [start]: the card's start, a local datetime. *)
  | Deleted of int

type entry = { change : change; mutable ok : bool }

let entries = Yuka.State.make ([] : entry list)

(* What a submit of a span's form, or of the tracker, changes on the list. *)
let of_save (i : Actions.span_save) ~now =
  let tags = String.concat " " i.tags and note = String.concat "" i.note in
  match (i.op, i.id) with
  | Some "delete", Some id -> Some (Deleted id)
  | Some "stop", Some id -> Some (Stopped { id; tags; note; start = Option.value i.start ~default:""; at = now })
  | Some "continue", Some _ -> Some (Started { tags; note; at = now })
  | None, None when i.start = None -> Some (Started { tags; note = ""; at = now })
  | _ -> None

(** The [run] of the span_save forms: the action call, with its change
    shown while it runs. *)
let run (i : Actions.span_save) =
  let call = Yuka.Action.call Actions.span_save i in
  (match if !Platform.pathname () = "/timesheet/list" then of_save i ~now:(!Platform.now ()) else None with
   | None -> ()
   | Some change ->
       let e = { change; ok = false } in
       Yuka.State.update entries (fun l -> l @ [ e ]);
       Yuka.Async.on_result call (function
         | Ok (Ok (Ok _)) -> e.ok <- true
         | _ -> Yuka.State.update entries (List.filter (fun x -> x != e))));
  call

let settle () = Yuka.State.update entries (List.filter (fun e -> not e.ok))
