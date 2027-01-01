let wanderer : Agent.agent_class =
  Robots.scripted "wanderer" "book/villager.png" Color.white (fun { me ; _ } ->
    let rec stroll (d : Direction.t) (steps : int) : unit =
      if steps > 0 then
        match Walking.try_walk me d with
        | Success -> stroll d (steps - 1)
        | Failure -> ()
    in
    while true do
      stroll (List.nth Direction.all (Random.int 4)) (1 + Random.int 5);
      Script.wait_seconds 0.5
    done
  )
