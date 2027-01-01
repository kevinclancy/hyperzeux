(** Natural cubic splines: smooth functions that pass through a given set of points *)

type t
(** A twice-differentiable function of one variable *)

val create : float array -> float array -> t
(** [create xs ys] is the spline passing through the points [(xs.(i), ys.(i))].

    ## Requires

    * [xs] and [ys] have the same length, which is at least two

    * [xs] is strictly increasing *)

val eval : t -> float -> float
(** [eval spline x] is the value of [spline] at [x] *)

(* LAW:
   eval (create xs ys) xs.(i) = ys.(i), up to rounding error
*)

(* LAW:
   If the points lie on a line, then so does the whole spline, up to rounding error
*)
