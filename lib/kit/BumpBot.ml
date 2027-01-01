(** Agents that do something when somebody walks into them, such as strike up a conversation *)

let create ?(speed : float = 0.3)
           (name : string)
           (sprite : Sprite.t)
           (color : Color.t)
           (script : Agent.context -> PuppetExternal.t -> unit) : Agent.agent_class =
  (** [create ?speed name sprite color script] is an agent class named [name] whose agents run
      [script context other] each time some other agent, [other], bumps into them. Bumps
      received while the script is running are ignored. *)
  let module State = Agent.State in

  let rec idle : unit State.blueprint = {
    (State.empty "Idle") with
      on_event = (fun _ () (Bumped_by other) ->
        Some (State.create running_script other)
      )
  }

  and running_script : PuppetExternal.t State.blueprint = {
    (State.empty "RunningScript") with
      script = (fun context other ->
        script context other;
        State.set_state (State.create idle ())
      )
  } in

  { name ; sprite ; color ; speed ; initial_state = (fun () -> State.create idle ()) }
