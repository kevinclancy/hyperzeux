(** Draws the static objects of a board's layers.

    Drawing thousands of cells one by one on every frame would be wasteful, since hardly any of them ever change. Instead, we
    keep pictures of the parts of each layer that are on the screen, and retouch the cells that have changed. *)

type t
(** A collection of pictures *)

val create : Assets.t -> texture_name:(string -> string) -> t
(** [create assets ~texture_name] is an empty collection of pictures, where [texture_name object_name] is the
    name of the texture that depicts the static object named [object_name] *)

val draw : t -> string -> TileGrid.t -> View.t -> unit
(** [draw scenery layer_name tiles view] draws the part of [tiles] that is visible through [view] onto the whole screen.

    Precondition: nobody else calls [TileGrid.take_changes tiles] *)

val unload : t -> unit
(** Frees all pictures *)
