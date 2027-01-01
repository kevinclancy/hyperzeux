(** A rectangular grid of static objects: the scenery of a single layer.

    A grid remembers which of its cells have changed since it was last asked, so that whoever
    draws it only needs to redraw those cells. *)

type tile = {
  object_name : string ;
  (** The name of the static object occupying the cell *)

  color : Color.t ;
  (** The color to draw the static object with *)
}

type t
(** A mutable grid of tiles *)

type changes =
  | Everything
  (** Any cell may have changed *)
  | Cells of Cell.t list
  (** Only these cells may have changed. Lists each cell at most once. *)

val create : width:int -> height:int -> tile -> t
(** [create ~width ~height tile] is a grid with [width] columns and [height] rows, filled with [tile].

    Raises [Invalid_argument] unless both dimensions are between 1 and [Config.max_layer_size]. *)

val init : width:int -> height:int -> (Cell.t -> tile) -> t
(** [init ~width ~height f] is a grid whose tile at each cell [c] is [f c] *)

val width : t -> int
val height : t -> int

val contains : t -> Cell.t -> bool
(** [contains grid cell] Is [cell] inside the boundaries of [grid]? *)

val get : t -> Cell.t -> tile
(** [get grid cell] is the tile at [cell].

    Precondition: [contains grid cell] *)

val set : t -> Cell.t -> tile -> unit
(** [set grid cell tile] replaces the tile at [cell].

    Precondition: [contains grid cell] *)

val copy : t -> t
(** An independent grid with the same contents *)

val resize : t -> width:int -> height:int -> tile -> t
(** [resize grid ~width ~height tile] is a new grid with the given dimensions. It agrees with [grid] on the cells
    that they have in common and is filled with [tile] elsewhere. *)

val iter : t -> (Cell.t -> tile -> unit) -> unit
(** [iter grid f] calls [f] on every cell and its tile, row by row *)

val take_changes : t -> changes
(** [take_changes grid] describes the cells changed since the previous call,
    or [Everything] if there was no previous call *)

(* LAW:
   get (set grid c tile; grid) c = tile, and other cells are unaffected
*)

(* LAW:
   If nothing is set between two calls to take_changes, the second returns Cells []
*)

(* LAW:
   If get grid c differs between two calls to take_changes, then the second call
   returns either Everything or a list containing c
*)
