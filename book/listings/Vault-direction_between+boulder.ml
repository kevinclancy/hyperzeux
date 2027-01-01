let direction_between (from : Cell.t) (target : Cell.t) : Direction.t option =
  (** The direction that leads from one cell to the other, or [None] if they aren't adjacent *)
  List.find_opt (fun d -> Cell.step from d = target) Direction.all

let boulder : Agent.agent_class =
  let rec resting : unit Agent.State.blueprint = {
    (Agent.State.empty "Resting") with
      on_event = (fun { me ; _ } () (Bumped_by other) ->
        let pusher = (PuppetExternal.get_pos other).cell in
        Option.map
          (fun d -> Agent.State.create rolling d)
          (direction_between pusher (Puppet.get_pos me).cell)
      )
  }

  and rolling : Direction.t Agent.State.blueprint = {
    (Agent.State.empty "Rolling") with
      script = (fun { me ; _ } d ->
        ignore (Walking.try_walk me d);
        Agent.State.set_state (Agent.State.create resting ())
      )
  } in
  {
    name = "boulder" ;
    sprite = Still "book/boulder.png" ;
    color = Color.white ;
    speed = 1. ;
    initial_state = (fun () -> Agent.State.create resting ())
  }
