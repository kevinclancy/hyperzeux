(** Finds shortest paths through a grid *)

val find : width:int -> height:int -> walkable:(Cell.t -> bool) -> Cell.t -> Cell.t -> Direction.t list option
(** [find ~width ~height ~walkable start goal] is a shortest sequence of steps leading from [start] to [goal],
    or [None] if there isn't one.

    ## Parameters

    * [width], [height] - The dimensions of the grid

    * [walkable] - Can the given cell be stepped into? It is only asked about cells inside the grid, and
                   never about [start], since whoever is asking for directions is already there.

    ## Requires

    * [start] and [goal] are inside the grid *)

(* LAW:
   If find start goal = Some path, then following path from start ends at goal,
   and every cell stepped into along the way is walkable
*)

(* LAW:
   If find start goal = Some path, then no walkable route from start to goal is shorter than path
*)

(* LAW:
   If find start goal = None, then there is no walkable route from start to goal
*)
