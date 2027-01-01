(** The gate to the grove, along with what opens it *)

open Hyperzeux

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

let lever : Agent.agent_class =
  (** Returns the boulder to where it started, in case it gets stuck in a corner *)
  let up, down = (Scenery.image "lever_up", Scenery.image "lever_down") in
  BumpBot.create "lever" (Still up) Color.white (fun { board ; me } _ ->
    board.send Boulder.recall ();
    Puppet.set_texture me down;
    Script.wait_seconds 0.5;
    Puppet.set_texture me up
  )
