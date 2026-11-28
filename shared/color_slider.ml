(* react-color's SliderPicker of Traggo's tag dialogs: a hue slider and
   five swatches of that hue, and a native color input. *)

(* The picker of the State [color]; [name]: of the color input, which
   posts it. The Create Tag dialog of Tag_input gives none. A
   plain module, so that both islands can use it. *)
let picker ?name color =
  let hue = Yuka.State.make (Color.hue (Yuka.State.peek color)) in
  Yuka.element "div" [ Yuka.attr "class" "color-picker" ]
    [
      Yuka.element "input"
        [ Yuka.attr "type" "range"; Yuka.attr "min" "0"; Yuka.attr "max" "359"; Yuka.attr "class" "hue-slider";
          Yuka.attr "aria-label" "Hue";
          Yuka.hole_attr "value" (fun () -> Some (string_of_int (int_of_float (Yuka.State.get hue))));
          Yuka.on "input" (fun e ->
              let h = Float.of_string (Yuka.Event.target_value e) in
              Yuka.State.set hue h;
              Yuka.State.set color (Color.hex_of_hsl h 0.5 0.8)) ]
        [];
      Yuka.hole (fun () ->
          let h = Yuka.State.get hue in
          Yuka.element "div" [ Yuka.attr "class" "swatches" ]
            (List.map
               (fun l ->
                 let c = Color.hex_of_hsl h 0.5 l in
                 Yuka.element "button"
                   [ Yuka.attr "type" "button"; Yuka.attr "class" (if c = Yuka.State.get color then "swatch active" else "swatch");
                     Yuka.attr "style" ("background:" ^ c); Yuka.attr "aria-label" c;
                     Yuka.on "click" (fun _ -> Yuka.State.set color c) ]
                   [])
               Color.swatch_lightness));
      Yuka.element "input"
        ([ Yuka.attr "type" "color"; Yuka.attr "class" "color-input"; Yuka.attr "aria-label" "Color";
           Yuka.hole_attr "value" (fun () -> Some (Yuka.State.get color));
           Yuka.on "input" (fun e ->
               let c = Yuka.Event.target_value e in
               Yuka.State.set color c;
               Yuka.State.set hue (Color.hue c)) ]
        @ match name with Some n -> [ Yuka.attr "name" n ] | None -> [])
        [];
    ]
