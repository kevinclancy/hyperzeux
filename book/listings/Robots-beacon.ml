let beacon : Agent.agent_class =
  scripted "beacon" "book/lamp.png" Color.red (fun { me ; _ } ->
    while true do
      List.iter (fun color ->
        Puppet.set_color me color;
        Script.wait_seconds 0.25
      ) [ Color.red ; Color.yellow ; Color.white ; Color.yellow ]
    done
  )
