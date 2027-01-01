and following : unit State.blueprint = {
  (State.empty "Following") with
    script = (fun ({ board ; me } as context) () ->
      Puppet.set_color me gold;
      let player = board.get_puppet Player.agent_name in
      while true do
        match Steering.route_to context player with
        | Some (d :: _ :: _) -> ignore (Walking.try_walk me d)
        | Some _ -> Script.wait 1 (* Close enough. Any closer, and we'd be in the way. *)
        | None -> Script.wait 10
      done
    ) ;

    on_event = (fun _ () (Bumped_by _) -> Some (State.create dodging ())) ;

    handlers = (fun () -> [
      State.on scatter (fun _ () -> Some (State.create fleeing ())) ;
      State.on gather (fun _ () -> Some (State.create perching ()))
    ])
}

and dodging : unit State.blueprint = {
  (* Gets out of the player's way, so that fireflies can't trap the player in a dead end *)
  (State.empty "Dodging") with
    script = (fun { me ; _ } () ->
      for _ = 1 to 3 do
        ignore (Walking.try_walk me (random_direction ()))
      done;
      State.set_state (State.create following ())
    ) ;

    handlers = (fun () -> [
      State.on scatter (fun _ () -> Some (State.create fleeing ())) ;
      State.on gather (fun _ () -> Some (State.create perching ()))
    ])
}
