(** Finding the way to somebody who won't stand still *)

open Hyperzeux

let distance (a : Position.t) (b : Position.t) : int =
  (** The number of steps between two positions, if nothing were in the way *)
  abs (a.cell.x - b.cell.x) + abs (a.cell.y - b.cell.y)

let direction_to (a : Position.t) (b : Position.t) : Direction.t option =
  (** The direction that leads from [a] to [b], or [None] if they aren't adjacent *)
  List.find_opt (fun d -> Position.step a d = b) Direction.all

let route_to ({ board ; me } : Agent.context) (other : PuppetExternal.t)
             : Direction.t list option =
  (** A shortest route to one of the cells beside [other], or [None] if there isn't one.
      We can't ask for a route to [other]'s own cell, because it's occupied. *)
  let here, there = (Puppet.get_pos me, PuppetExternal.get_pos other) in
  if distance here there = 1 then
    Some []
  else
    Direction.all
    |> List.filter_map (fun d -> board.get_path here (Position.step there d))
    |> List.sort List.compare_lengths
    |> fun routes -> List.nth_opt routes 0
