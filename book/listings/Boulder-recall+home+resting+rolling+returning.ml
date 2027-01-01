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
