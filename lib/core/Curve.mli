(** Smooth curves through the plane, which can be traveled at a constant speed *)

type t
(** A curve *)

val through : Vec2.t list -> t option
(** [through points] is a smooth curve which visits [points] in order, or [None] if there are fewer than two points *)

val length : t -> float
(** The length of the curve, in pixels *)

val at : t -> float -> Vec2.t
(** [at curve s] is the point reached by traveling a distance of [s] along [curve] from its start.
    Distances below zero and above [length curve] are treated as the start and end of the curve, respectively. *)

(* LAW:
   at curve 0 is the first point and at curve (length curve) is the last point, up to rounding error
*)

(* LAW:
   The distance between (at curve s) and (at curve t) is at most |s - t|, up to approximation error
*)
