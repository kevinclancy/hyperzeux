(** What the world is made out of *)

open Hyperzeux

let image (name : string) : string =
  Printf.sprintf "lantern/%s.png" name

let solid (name : string) : StaticObject.t =
  StaticObject.create name (image name) ~traversable:false

let open_ground (name : string) : StaticObject.t =
  StaticObject.create name (image name) ~traversable:true

let static_objects : StaticObject.t list =
  List.map solid [
    "tree" ; "water" ; "rock" ; "berries" ; "palisade" ; "thatch" ; "house_wall" ; "window" ;
    "door" ; "gate" ; "shrine" ; "lantern_out" ; "lantern" ; "lamp_out" ; "lamp_lit"
  ]
  @ List.map open_ground [ "path" ; "plate" ]

let replace (board : BoardInterface.t) (region : string) (object_name : string) : unit =
  (** Fills [region] with the static object named [object_name] *)
  board.draw_text region ~fill:object_name Color.white []
