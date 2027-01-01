let lever : Agent.agent_class =
  let sprite (is_on : bool) : Sprite.t =
    Still (if is_on then "book/lever_down.png" else "book/lever_up.png")
  in
  let rec resting : bool Agent.State.blueprint = {
    (Agent.State.empty "Resting") with
      on_event = (fun { board ; me } is_on (Bumped_by _) ->
        Puppet.set_sprite me (sprite (not is_on));
        board.send switched (not is_on);
        Some (Agent.State.create resting (not is_on))
      )
  } in
  {
    name = "lever" ;
    sprite = sprite false ;
    color = Color.white ;
    speed = 1. ;
    initial_state = (fun () -> Agent.State.create resting false)
  }
