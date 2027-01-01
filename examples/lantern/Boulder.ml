(** A boulder, which can be pushed around, and sent back to where it started *)

open Hyperzeux
module State = Agent.State

let recall : unit Channel.t = Channel.create "recall"
(** Makes the boulder roll back to where it started *)

let home = "boulder home"
(** The waypoint where the boulder starts *)

let rec resting : unit State.blueprint = {
  (State.empty "Resting") with
    on_event = (fun { me ; _ } () (Bumped_by other) ->
      Option.map
        (fun d -> State.create rolling d)
        (Steering.direction_to (PuppetExternal.get_pos other) (Puppet.get_pos me))
    ) ;

    handlers = (fun () -> [
      State.on recall (fun _ () -> Some (State.create returning ()))
    ])
}

and rolling : Direction.t State.blueprint = {
  (State.empty "Rolling") with
    script = (fun { me ; _ } d ->
      ignore (Walking.try_walk me d);
      State.set_state (State.create resting ())
    )
}

and returning : unit State.blueprint = {
  (State.empty "Returning") with
    script = (fun context () ->
      Walking.walk_to context home;
      State.set_state (State.create resting ())
    )
}

let agent_class : Agent.agent_class = {
  name = "boulder" ;
  sprite = Still (Scenery.image "boulder") ;
  color = Color.white ;
  speed = 1. ;
  initial_state = (fun () -> State.create resting ())
}
