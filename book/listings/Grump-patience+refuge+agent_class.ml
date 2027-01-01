let patience = 3
(** How many times the grump can be bumped into before he has had enough *)

let refuge = "peace and quiet"
(** The waypoint where the grump goes to be alone *)

let agent_class : Agent.agent_class = {
  name = "grump" ;
  sprite = Still "book/villager.png" ;
  color = Color.white ;
  speed = 0.6 ;
  initial_state = (fun () -> State.create dozing 0)
}
