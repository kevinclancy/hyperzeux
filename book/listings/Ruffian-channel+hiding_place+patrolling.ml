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
