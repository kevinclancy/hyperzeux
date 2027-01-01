let shrine : RegionAgent.region_agent_class =
  (** Invites fireflies to settle down whenever the player visits *)
  Trigger.create "shrine" ~repeat:true (fun board _ ->
    board.send Firefly.gather ()
  )
