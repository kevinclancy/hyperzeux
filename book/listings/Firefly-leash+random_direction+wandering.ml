let leash = 4
(** How far from home a firefly will fly of its own accord *)

let random_direction () : Direction.t =
  List.nth Direction.all (Random.int 4)

let rec wandering : unit State.blueprint = {
  (State.empty "Wandering") with
    script = (fun { board ; me } () ->
      Puppet.set_color me pale;
      let home = board.get_waypoint (home me) in
      while true do
        let d = random_direction () in
        if Steering.distance (Position.step (Puppet.get_pos me) d) home <= leash then
          ignore (Walking.try_walk me d);
        Script.wait_seconds 0.3
      done
    ) ;

    on_event = (fun _ () (Bumped_by other) ->
      if PuppetExternal.get_name other = Player.agent_name then
        Some (State.create following ())
      else
        None
    )
}
