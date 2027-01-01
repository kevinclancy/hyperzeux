let rec standing : unit State.blueprint = {
  (State.empty "Standing") with
    on_key_pressed = (fun _ () key ->
      Option.map (fun d -> State.create hopping d) (Player.direction_of_key key)
    )
}

and hopping : Direction.t State.blueprint = {
  (State.empty "Hopping") with
    script = (fun { me ; _ } d ->
      ignore (Walking.try_walk me d);
      State.set_state (State.create standing ())
    )
}
