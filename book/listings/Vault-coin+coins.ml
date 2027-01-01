let coin (name : string) : RegionAgent.region_agent_class =
  Trigger.create name (fun board _ ->
    board.draw_text name ~fill:"empty" Color.white []
  )

let coins : string list = [ "coin 1" ; "coin 2" ; "coin 3" ]
