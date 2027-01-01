let walk_steps (me : Puppet.t) (d : Direction.t) (n : int) : unit =
  (** Takes [n] steps in direction [d] *)
  for _ = 1 to n do
    Walking.walk me d
  done

let sentry : Agent.agent_class =
  scripted "sentry" "book/robot.png" Color.skyblue (fun { me ; _ } ->
    while true do
      walk_steps me East 6;
      Script.wait_seconds 0.5;
      walk_steps me West 6;
      Script.wait_seconds 0.5
    done
  )
