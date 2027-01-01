(** Decides what happens when many agents try to move at the same instant.

    The rules come from "Modelling MegaZeux" (https://kevinclancy.github.io/modelling-computer-games/). No agent
    gets to go first. Instead, all requests are judged against the state of the board before anybody has moved:

    * A move into a solid cell, or off the edge of the board, fails.

    * A move into a cell where an agent currently is fails, even if that agent is about to leave.

    * If several agents try to move into the same free cell, then one of them, chosen at random, succeeds. *)

type 'agent request = {
  agent : 'agent ;
  (** The agent that wants to move *)

  target : Position.t ;
  (** The position it wants to move to *)
}

type 'agent outcome =
  | Moved
  (** The agent moves to its target *)
  | Hit of 'agent
  (** The agent stays put, because it ran into another agent: either one that was already at the target,
      or the one that was chosen to move there instead *)
  | Obstructed
  (** The agent stays put, because its target is solid or off the edge of the board *)

val resolve : Random.State.t ->
              is_open:(Position.t -> bool) ->
              occupant:(Position.t -> 'agent option) ->
              'agent request list ->
              ('agent request * 'agent outcome) list
(** [resolve rng ~is_open ~occupant requests] decides the outcome of each request, in the order listed.

    ## Parameters

    * [rng] - Chooses the winners

    * [is_open] - Is the given position on the board and free of solid scenery?

    * [occupant] - The agent currently at the given position, if any. Only asked about open positions.

    * [requests] - At most one request per agent *)

(* LAW:
   At most one request for each target has outcome Moved, and only if the target is open and has no occupant
*)

(* LAW:
   If a target is open and has no occupant, then exactly one of the requests for it has outcome Moved,
   and each of them is equally likely to be the one. In particular, the order of the requests doesn't matter.
*)
