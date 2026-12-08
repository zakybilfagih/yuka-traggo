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

(* The time each submit in flight was first listed, by its input: [changes]
   runs again when a submit's answer comes, with the same input, and a Stop
   ends at the click, not at the answer. *)
let clicks : (Actions.span_save * float) list ref = ref []

(** The changes of the span_save submits in flight, oldest first. [at] is
    the time of the click. *)
let changes pending =
  let now = !Platform.now () in
  clicks :=
    List.map
      (fun (p : Actions.span_save Yuka.Action.pending) ->
        (p.input, match List.assq_opt p.input !clicks with Some at -> at | None -> now))
      pending;
  List.filter_map (fun (input, now) -> of_save input ~now) !clicks
