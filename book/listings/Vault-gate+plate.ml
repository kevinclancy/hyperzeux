let gate = "gate"
(** The region which the gate fills while it is closed *)

let plate : RegionAgent.region_agent_class =
  let set_gate (board : BoardInterface.t) (object_name : string) : unit =
    board.draw_text gate ~fill:object_name Color.white []
  in
  let watching : unit RegionAgent.State.blueprint = {
    (RegionAgent.State.empty "Watching") with
      on_event = (fun board () event ->
        begin match event with
        | Entered_by _ -> set_gate board "empty"
        | Exited_by _ -> set_gate board "gate"
        end;
        None
      )
  } in
  { name = "plate" ; initial_state = (fun () -> RegionAgent.State.create watching ()) }
