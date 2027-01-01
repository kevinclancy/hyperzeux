type filter =
  | PlayerOnly
  | PuppetNamed of string
  | AnyPuppet

let create ?(filter : filter = PlayerOnly)
           ?(repeat : bool = false)
           (name : string)
           (script : BoardInterface.t -> PuppetExternal.t -> unit) : RegionAgent.region_agent_class =
  let module State = RegionAgent.State in

  let should_trigger (puppet : PuppetExternal.t) : bool =
    match filter with
    | PlayerOnly -> String.equal (PuppetExternal.get_name puppet) Player.agent_name
    | PuppetNamed name -> String.equal (PuppetExternal.get_name puppet) name
    | AnyPuppet -> true
  in

  let rec waiting : unit State.blueprint = {
    (State.empty "Waiting") with
      on_event = (fun _ () event ->
        match event with
        | Entered_by puppet when should_trigger puppet ->
          Some (State.create running_script puppet)
        | Entered_by _ | Exited_by _ ->
          None
      )
  }

  and running_script : PuppetExternal.t State.blueprint = {
    (State.empty "RunningScript") with
      script = (fun board puppet ->
        script board puppet;
        if repeat then State.set_state (State.create waiting ())
      )
  } in

  { name ; initial_state = (fun () -> State.create waiting ()) }
