let forgiving_grump : Agent.agent_class =
  let module State = Agent.State in
  let rec dozing : int State.blueprint = {
    (State.empty "Dozing") with
      script = (fun _ bumps ->
        if bumps > 0 then begin
          Script.wait_seconds 10.;
          State.set_state (State.create dozing 0)
        end
      ) ;

      on_event = (fun _ bumps (Bumped_by _) -> Some (State.create grumbling (bumps + 1)))
  }

  and grumbling : int State.blueprint = {
    (State.empty "Grumbling") with
      script = (fun { me ; _ } bumps ->
        Puppet.set_color me (if bumps < 3 then Color.yellow else Color.red);
        Script.wait_seconds 1.;
        Puppet.set_color me Color.white;
        State.set_state (State.create dozing bumps)
      )
  } in
  { Grump.agent_class with
      name = "forgiving grump" ;
      initial_state = (fun () -> State.create dozing 0) }
