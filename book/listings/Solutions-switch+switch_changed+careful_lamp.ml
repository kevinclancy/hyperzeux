type switch = {
  lever : string ;
  (** The name of the lever that was pulled *)

  is_on : bool ;
}

let switch_changed : switch Channel.t = Channel.create "switch_changed"

let careful_lamp : Agent.agent_class =
  (* The data is the list of levers that are on *)
  let rec listening : string list Agent.State.blueprint = {
    (Agent.State.empty "Listening") with
      script = (fun { me ; _ } levers ->
        Puppet.set_color me (if List.length levers >= 2 then Color.yellow else Levers.dark)
      ) ;

      handlers = (fun levers -> [
        Agent.State.on switch_changed (fun _ { lever ; is_on } ->
          let others = List.filter (fun name -> name <> lever) levers in
          Some (Agent.State.create listening (if is_on then lever :: others else others))
        )
      ])
  } in
  { Levers.lamp with
      name = "careful lamp" ;
      initial_state = (fun () -> Agent.State.create listening []) }
