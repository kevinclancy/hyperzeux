let rounds : string list = [ "bakery" ; "well" ; "gatehouse" ]
(** The waypoints that the courier visits *)

let courier : Agent.agent_class =
  Robots.scripted "courier" "book/villager.png" Color.yellow (fun context ->
    while true do
      List.iter (fun stop ->
        Walking.walk_to context stop;
        Script.wait_seconds 2.
      ) rounds
    done
  )
