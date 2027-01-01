let marcher : Agent.agent_class =
  Robots.scripted "marcher" "book/robot.png" Color.white (fun { me ; _ } ->
    while true do
      Walking.walk me East
    done
  )
