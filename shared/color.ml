(* Colors of tags: react-color's SliderPicker, which Traggo's tag dialogs
   use, and get-best-contrast-color, which picks the text of a TagChip. *)

let hex_of_rgb (r, g, b) =
  let c x = max 0 (min 255 (int_of_float (Float.round (x *. 255.)))) in
  Printf.sprintf "#%02x%02x%02x" (c r) (c g) (c b)

let rgb_of_hex s =
  let s = if String.length s > 0 && s.[0] = '#' then String.sub s 1 (String.length s - 1) else s in
  if String.length s <> 6 then None
  else
    match (int_of_string_opt ("0x" ^ String.sub s 0 2), int_of_string_opt ("0x" ^ String.sub s 2 2), int_of_string_opt ("0x" ^ String.sub s 4 2)) with
    | Some r, Some g, Some b -> Some (Float.of_int r /. 255., Float.of_int g /. 255., Float.of_int b /. 255.)
    | _ -> None

(** [h] in degrees, [s] and [l] from 0 to 1. *)
let hex_of_hsl h s l =
  let c = (1. -. Float.abs ((2. *. l) -. 1.)) *. s in
  let h' = Float.rem (Float.rem h 360. +. 360.) 360. /. 60. in
  let x = c *. (1. -. Float.abs (Float.rem h' 2. -. 1.)) in
  let r, g, b =
    if h' < 1. then (c, x, 0.) else if h' < 2. then (x, c, 0.) else if h' < 3. then (0., c, x)
    else if h' < 4. then (0., x, c) else if h' < 5. then (x, 0., c) else (c, 0., x)
  in
  let m = l -. (c /. 2.) in
  hex_of_rgb (r +. m, g +. m, b +. m)

(** The hue of a color in degrees, 0 for a grey or an invalid color. *)
let hue hex =
  match rgb_of_hex hex with
  | None -> 0.
  | Some (r, g, b) ->
      let mx = max r (max g b) and mn = min r (min g b) in
      let d = mx -. mn in
      if d = 0. then 0.
      else
        let h = if mx = r then Float.rem ((g -. b) /. d) 6. else if mx = g then ((b -. r) /. d) +. 2. else ((r -. g) /. d) +. 4. in
        Float.rem ((h *. 60.) +. 360.) 360.

(* The lightness of SliderPicker's five swatches, at saturation 0.5. *)
let swatch_lightness = [ 0.8; 0.65; 0.5; 0.35; 0.2 ]

(* WCAG relative luminance and contrast, as get-best-contrast-color. *)
let luminance hex =
  match rgb_of_hex hex with
  | None -> 1.
  | Some (r, g, b) ->
      let lin c = if c <= 0.03928 then c /. 12.92 else Float.pow ((c +. 0.055) /. 1.055) 2.4 in
      (0.2126 *. lin r) +. (0.7152 *. lin g) +. (0.0722 *. lin b)

(** The text color of a chip of [hex], as TagChip's bestContrast(color, ['#fff', '#000']): white or black, whichever contrasts more. *)
let text_on hex =
  let l = luminance hex in
  (* get-contrast-ratio floors to two decimals; on a tie the first, white, wins. *)
  let ratio a b = Float.of_int (int_of_float (((max a b +. 0.05) /. (min a b +. 0.05)) *. 100.)) /. 100. in
  if ratio l 1. >= ratio l 0. then "#fff" else "#000"
