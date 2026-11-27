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

(* color-hash 1.0.3, which colors the events of Traggo's calendar
   (timespan/colorutils.ts). JavaScript numbers are doubles, so the hash is
   a float as there. *)

(* The UTF-16 code units of a UTF-8 string, as charCodeAt. *)
let utf16_units s =
  let d = String.get_utf_8_uchar in
  let rec go i acc =
    if i >= String.length s then List.rev acc
    else
      let u = d s i in
      let c = Uchar.to_int (Uchar.utf_decode_uchar u) in
      let acc =
        if c >= 0x10000 then
          let c' = c - 0x10000 in
          (0xDC00 lor (c' land 0x3FF)) :: (0xD800 lor (c' lsr 10)) :: acc
        else c :: acc
      in
      go (i + Uchar.utf_decode_length u) acc
  in
  go 0 []

(* bkdr-hash.js *)
let bkdr_hash s =
  let seed = 131. and seed2 = 137. in
  let max_safe = Float.trunc (9007199254740991. /. seed2) in
  List.fold_left
    (fun hash c ->
      let hash = if hash > max_safe then Float.trunc (hash /. seed2) else hash in
      (hash *. seed) +. Float.of_int c)
    0. (utf16_units (s ^ "x"))

(* HSL2RGB of color-hash, with Math.round. *)
let hsl2rgb h s l =
  let h = h /. 360. in
  let q = if l < 0.5 then l *. (1. +. s) else l +. s -. (l *. s) in
  let p = (2. *. l) -. q in
  List.map
    (fun c ->
      let c = if c < 0. then c +. 1. else c in
      let c = if c > 1. then c -. 1. else c in
      let c =
        if c < 1. /. 6. then p +. ((q -. p) *. 6. *. c)
        else if c < 0.5 then q
        else if c < 2. /. 3. then p +. ((q -. p) *. 6. *. ((2. /. 3.) -. c))
        else p
      in
      int_of_float (Float.floor ((c *. 255.) +. 0.5)))
    [ h +. (1. /. 3.); h; h -. (1. /. 3.) ]

(** [new ColorHash({saturation; lightness}).hex(s)], one saturation and
    one lightness, as colorutils.ts gives. *)
let color_hash ~saturation ~lightness s =
  let hash = bkdr_hash s in
  let h = Float.rem hash 359. in
  String.concat "" ("#" :: List.map (Printf.sprintf "%02x") (hsl2rgb h saturation lightness))

(** colorutils.ts's calculateColor: [`Bold] is the background of an event,
    [`None] its border. *)
let calculate ~dark mode s =
  match (mode, dark) with
  | `Bold, true -> color_hash ~saturation:0.35 ~lightness:0.35 s
  | `Bold, false -> color_hash ~saturation:0.5 ~lightness:0.6 s
  | `None, true -> color_hash ~saturation:0.35 ~lightness:0.5 s
  | `None, false -> color_hash ~saturation:0.5 ~lightness:0.4 s

(** Material UI 4's palette.getContrastText: white when its contrast ratio
    with the color is at least 3, else black at 87%. The luminance is
    rounded to 3 decimals there. *)
let contrast_text hex =
  let l = Float.round (luminance hex *. 1000.) /. 1000. in
  if (Float.max l 1. +. 0.05) /. (Float.min l 1. +. 0.05) >= 3. then "#fff" else "rgba(0, 0, 0, 0.87)"
