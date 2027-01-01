and gloating : unit State.blueprint = {
  (State.empty "Gloating") with
    script = (fun { board ; me } () ->
      board.send Firefly.scatter ();
      for _ = 1 to 4 do
        Puppet.set_color me Color.yellow;
        Script.wait_seconds 0.2;
        Puppet.set_color me Color.red;
        Script.wait_seconds 0.2
      done;
      State.set_state (State.create patrolling ())
    )
}
