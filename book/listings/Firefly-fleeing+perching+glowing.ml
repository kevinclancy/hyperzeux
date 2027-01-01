and fleeing : unit State.blueprint = {
  (State.empty "Fleeing") with
    script = (fun ({ me ; _ } as context) () ->
      Puppet.set_color me Color.red;
      Walking.walk_to context (home me);
      State.set_state (State.create wandering ())
    )
}

and perching : unit State.blueprint = {
  (State.empty "Perching") with
    script = (fun ({ board ; me } as context) () ->
      Walking.walk_to context (perch me);
      board.send perched (Puppet.get_name me);
      State.set_state (State.create glowing ())
    )
}

and glowing : unit State.blueprint = {
  (State.empty "Glowing") with
    script = (fun { me ; _ } () ->
      while true do
        Puppet.set_color me gold;
        Script.wait_seconds 0.5;
        Puppet.set_color me Color.white;
        Script.wait_seconds 0.5
      done
    )
}
