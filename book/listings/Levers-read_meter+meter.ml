let read_meter : int Reply.t Channel.t = Channel.create "read_meter" ~expected_subscribers:1
(** Asks how many times a lever has been pulled *)

let meter : AmbientAgent.ambient_agent_class =
  let rec counting : int AmbientAgent.State.blueprint = {
    (AmbientAgent.State.empty "Counting") with
      handlers = (fun count -> [
        AmbientAgent.State.on switched (fun _ _ ->
          Some (AmbientAgent.State.create counting (count + 1))
        ) ;
        AmbientAgent.State.on read_meter (fun board reply ->
          board.fulfil reply count;
          None
        )
      ])
  } in
  { name = "meter" ; initial_state = (fun () -> AmbientAgent.State.create counting 0) }
