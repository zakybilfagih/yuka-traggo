(** timespan/suggestvalue.go: up to 10 values used with the key [k] that
    contain [q]; the input is [[k; q]]. *)
let suggest_values =
  Yuka.Action.query ~name:"suggest_values" ~input:(Yuka.Codec.list Yuka.Codec.string) ~output:(Yuka.Codec.list Yuka.Codec.string)
