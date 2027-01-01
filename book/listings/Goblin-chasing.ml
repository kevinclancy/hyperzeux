and chasing : unit State.blueprint = {
  (State.empty "Chasing") with
    script = (fun ({ board ; me } as context) () ->
      Puppet.set_color me Color.red;
      let player = board.get_puppet Player.agent_name in
      let pounce () : unit =
        let d = Steering.direction_to (Puppet.get_pos me) (PuppetExternal.get_pos player) in
        match Option.map (Walking.try_walk me) d with
        | Some Failure -> State.set_state (State.create gloating ())
        | Some Success | None -> () (* The player slipped away *)
      in
      while true do
        match Steering.route_to context player with
        | Some (d :: _) -> ignore (Walking.try_walk me d)
        | Some [] -> pounce ()
        | None -> Script.wait 10
      done
    ) ;

    handlers = (fun () -> [
      State.on trespassing (fun _ is_inside ->
        if is_inside then None else Some (State.create patrolling ())
      )
    ])
}
