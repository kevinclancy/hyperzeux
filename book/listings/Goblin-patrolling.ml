let rec patrolling : unit State.blueprint = {
  (State.empty "Patrolling") with
    script = (fun ({ me ; _ } as context) () ->
      Puppet.set_color me Color.green;
      while true do
        Walking.walk_to context "goblin west";
        Script.wait_seconds 1.;
        Walking.walk_to context "goblin east";
        Script.wait_seconds 1.
      done
    ) ;

    handlers = (fun () -> [
      State.on trespassing (fun _ is_inside ->
        if is_inside then Some (State.create chasing ()) else None
      )
    ])
}
