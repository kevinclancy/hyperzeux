let channel : unit AgentAcquisition.channel = AgentAcquisition.create "elder"
(** The address for acquiring the elder, who is available whenever she isn't talking *)

let rec waiting : unit State.blueprint = {
  (State.empty "Waiting") with
    on_event = (fun _ () (Bumped_by other) ->
      if PuppetExternal.get_name other = Player.agent_name then
        Some (State.create talking ())
      else
        None
    ) ;

    handlers = (fun () -> [
      AgentAcquisition.handler channel () ~return_state:(fun () -> State.create waiting ())
    ])
}

and talking : unit State.blueprint = {
  (State.empty "Talking") with
    script = (fun ({ board ; _ } as context) () ->
      let reply = Reply.create () in
      board.send ask_progress reply;
      Speech.say_as context (advice (Script.await reply));
      Speech.close board;
      State.set_state (State.create waiting ())
    )
}
