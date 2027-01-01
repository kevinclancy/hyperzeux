(** A ruffian who patrols in a small square until somebody bumps into him *)

open Hyperzeux

let channel : unit AgentAcquisition.channel = AgentAcquisition.create "ruffian"
(** The address for acquiring the ruffian. He is available while he is patrolling. *)

let hiding_place = "special_plant"
(** The name of the waypoint where the ruffian feels safe *)

let rec patrolling : unit Agent.State.blueprint = {
  (Agent.State.empty "Patrolling") with
    script = (fun { me ; _ } () ->
      while true do
        List.iter (fun d ->
          Walking.walk me d;
          Walking.walk me d
        ) Direction.all
      done
    ) ;

    on_event = (fun _ () (Bumped_by _) ->
      Some (Agent.State.create freaking_out ())
    ) ;

    handlers = (fun () -> [
      AgentAcquisition.handler channel ()
        ~return_state:(fun () -> Agent.State.create patrolling ())
    ])
}

and freaking_out : unit Agent.State.blueprint = {
  (Agent.State.empty "FreakingOut") with
    script = (fun context () ->
      Walking.walk_to context hiding_place
    ) ;

    on_key_pressed = (fun _ () key ->
      match key with
      | Up -> Some (Agent.State.create patrolling ())
      | _ -> None
    )
}

let agent_class : Agent.agent_class = {
  name = "ruffian" ;
  sprite = Still "big_board/characters/ruffian.png" ;
  color = Color.purple ;
  speed = 0.3 ;
  initial_state = (fun () -> Agent.State.create patrolling ())
}
