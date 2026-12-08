(* The changes of the timesheet list that its buttons show at once, before
   the server answers: Start and Continue add a running timer, Stop moves a
   timer to today's spans, Delete removes a span. They are the span_save
   submits that Yuka.Action.pending lists: from the click until the page
   that the save brings shows the change, or until the save fails. *)

type change =
  | Started of { tags : string; note : string; at : float }
      (** [at]: UTC seconds. [note]: Continue copies the span's. *)
  | Stopped of { id : int; tags : string; note : string; start : string; at : float }
      (** [start]: the card's start, a local datetime. *)
  | Deleted of int

(* What a submit of a span's form, or of the tracker, changes on the list. *)
let of_save (i : Actions.span_save) ~now =
  let tags = String.concat " " i.tags and note = String.concat "" i.note in
  match (i.op, i.id) with
  | Some "delete", Some id -> Some (Deleted id)
  | Some "stop", Some id -> Some (Stopped { id; tags; note; start = Option.value i.start ~default:""; at = now })
  | Some "continue", Some _ -> Some (Started { tags; note; at = now })
  | None, None when i.start = None -> Some (Started { tags; note = ""; at = now })
  | _ -> None

(** The changes of the span_save submits in flight, oldest first. [at] is
    now: the click was at most a round trip ago. *)
let changes pending =
  let now = !Platform.now () in
  List.filter_map (fun (p : Actions.span_save Yuka.Action.pending) -> of_save p.input ~now) pending
