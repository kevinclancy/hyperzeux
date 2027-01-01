(** Converts between the pixels of a layer and the pixels of the screen that it is displayed on *)

type t = {
  pos : Vec2.t ;
  (** The point of the layer displayed at the screen's top-left corner *)

  scale : float ;
  (** How many times larger than its actual size the layer is displayed. Must be positive. *)
}

val to_screen : t -> Vec2.t -> Vec2.t
(** [to_screen view p] is the point of the screen where the point [p] of the layer is displayed *)

val to_layer : t -> Vec2.t -> Vec2.t
(** [to_layer view p] is the point of the layer displayed at the point [p] of the screen *)

val cell_at : t -> Vec2.t -> Cell.t
(** [cell_at view p] is the cell displayed at the point [p] of the screen. It may be outside of the layer's boundaries. *)

val drag : t -> Vec2.t -> t
(** [drag view offset] moves the layer by [offset], measured in pixels of the screen *)

val zoom : t -> around:Vec2.t -> float -> t
(** [zoom view ~around scale] changes the scale of [view] to [scale], while keeping the point [around] of the screen fixed *)

(* LAW:
   to_layer view (to_screen view p) = p = to_screen view (to_layer view p), up to rounding error
*)

(* LAW:
   cell_at view (to_screen view (Cell.center c)) = c
*)

(* LAW:
   to_layer (zoom view ~around scale) around = to_layer view around, up to rounding error
*)
