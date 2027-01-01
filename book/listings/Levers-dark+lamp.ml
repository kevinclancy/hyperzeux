let dark : Color.t = Color.create 70 70 90 255

let lamp : Agent.agent_class =
  let listening : unit Agent.State.blueprint = {
    (Agent.State.empty "Listening") with
      handlers = (fun () -> [
        Agent.State.on switched (fun { me ; _ } is_on ->
          Puppet.set_color me (if is_on then Color.yellow else dark);
          None
        )
      ])
  } in
  {
    name = "lamp" ;
    sprite = Still "book/lamp.png" ;
    color = dark ;
    speed = 1. ;
    initial_state = (fun () -> Agent.State.create listening ())
  }
