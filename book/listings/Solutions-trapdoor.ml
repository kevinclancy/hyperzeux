let trapdoor : RegionAgent.region_agent_class =
  Trigger.create "threshold" (fun board _ ->
    Script.wait_seconds 0.5;
    board.draw_text "doorway" ~fill:"wall" Color.white []
  )
