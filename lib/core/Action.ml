(** The requests that a script makes of its environment, one per tick *)

type t =
  | Walk of Direction.t
  (** The agent intends to move to the adjacent cell in the given direction *)
  | Wait
  (** The agent intentionally does nothing *)

type result =
  | Success
  (** The environment performed the requested action *)
  | Failure
  (** The environment refused to perform the requested action, e.g. because something was in the way *)
