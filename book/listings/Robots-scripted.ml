let scripted (name : string)
             (sprite : string)
             (color : Color.t)
             (script : Agent.context -> unit) : Agent.agent_class =
  (** An agent class whose agents do nothing but run [script] *)
  let running : unit Agent.State.blueprint = {
    (Agent.State.empty "Running") with
      script = (fun context () -> script context)
  } in
  {
    name ;
    sprite = Still sprite ;
    color ;
    speed = 0.5 ;
    initial_state = (fun () -> Agent.State.create running ())
  }
