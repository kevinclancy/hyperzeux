(** How a puppet looks: which texture depicts it while it faces each direction *)

type t =
  | Still of string
  (** [Still texture_name] looks the same regardless of which way it faces *)
  | Facing of { north : string ; east : string ; south : string ; west : string }
  (** Has a separate texture for each direction *)

let texture_name (sprite : t) (facing : Direction.t) : string =
  (** The name of the texture depicting [sprite] when it faces the direction [facing] *)
  match sprite, facing with
  | Still name, _ -> name
  | Facing { north ; _ }, North -> north
  | Facing { east ; _ }, East -> east
  | Facing { south ; _ }, South -> south
  | Facing { west ; _ }, West -> west
