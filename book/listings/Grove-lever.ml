let lever : Agent.agent_class =
  (** Returns the boulder to where it started, in case it gets stuck in a corner *)
  let up, down = (Scenery.image "lever_up", Scenery.image "lever_down") in
  BumpBot.create "lever" (Still up) Color.white (fun { board ; me } _ ->
    board.send Boulder.recall ();
    Puppet.set_texture me down;
    Script.wait_seconds 0.5;
    Puppet.set_texture me up
  )
