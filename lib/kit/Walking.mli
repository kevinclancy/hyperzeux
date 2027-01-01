(** Scripts that move an agent around the board.

    Each of these takes the agent's own [Puppet.t], so only the agent itself can call them. *)

val try_walk : Puppet.t -> Direction.t -> Action.result
(** [try_walk me d] turns to face [d] and attempts to take one step in that direction. Returns [Failure] if
    something was in the way. *)

val walk : Puppet.t -> Direction.t -> unit
(** [walk me d] takes one step in direction [d]. If something is in the way, it keeps trying until it succeeds. *)

val walk_to : Agent.context -> string -> unit
(** [walk_to context waypoint_name] walks to the waypoint named [waypoint_name] by a shortest route.

    If something gets in the way, it finds a new route. If there is no route at all, it waits for one to open up. *)
