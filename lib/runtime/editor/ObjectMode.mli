(** Places static objects *)

include Mode.S

val select : t -> StaticObject.t -> unit
(** Changes the kind of object being placed *)
