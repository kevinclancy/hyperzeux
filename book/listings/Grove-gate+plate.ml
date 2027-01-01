let gate = "grove gate"
(** The region that the gate fills while it is closed *)

let plate : RegionAgent.region_agent_class =
  (** Holds the gate open for as long as somebody, or something, is standing on it *)
  let watching : unit RegionAgent.State.blueprint = {
    (RegionAgent.State.empty "Watching") with
      on_event = (fun board () event ->
        begin match event with
        | Entered_by _ -> Scenery.replace board gate "empty"
        | Exited_by _ -> Scenery.replace board gate "gate"
        end;
        None
      )
  } in
  { name = "grove plate" ; initial_state = (fun () -> RegionAgent.State.create watching ()) }
