(* The tags of the calendar's events while their card is open: the tag
   field of a span's card (Tag_input) writes the span's tags on each
   change, and the event's label (Cal_label) shows them at once, before
   the save answers. The card removes them when it goes; the page that
   comes then shows the saved tags. Only the browser writes this State
   (event handlers and cleanups), so on the server it stays empty. *)

let edited = Yuka.State.make ([] : (int * string) list)

let set id tags = Yuka.State.update edited (fun l -> (id, tags) :: List.remove_assoc id l)
let clear id = Yuka.State.update edited (List.remove_assoc id)

(** The tags the event of span [id] shows: those of its open card, else [default]. *)
let tags id ~default = match List.assoc_opt id (Yuka.State.get edited) with Some t -> t | None -> default

(** What getElementContent of CalendarPage.tsx shows in an event, as data:
    the "9:00 AM - 10:00 AM" line, the duration on its right (spans that
    have ended), the tags and how many lines they get. *)
type content =
  | Single_title  (** The tags on one line, cut with an ellipsis. *)
  | Single_date  (** The date line alone (no tags). *)
  | Date_single  (** The date line, then the tags on one line. *)
  | Clamp of int  (** The tags only, over this many lines. *)
  | Date_clamp of int  (** The date line, then the tags over this many lines. *)

(** [lines]: the quarter hours of the event. *)
let content ~lines ~has_end ~title =
  if lines < 2 then if title <> "" then Single_title else Single_date
  else if lines = 2 then if has_end then Date_single else Clamp 2
  else Date_clamp (lines - 1)
