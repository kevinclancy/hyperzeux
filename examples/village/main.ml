open Hyperzeux

(* A villager that talks when bumped into *)

let villager : Agent.agent_class =
  BumpBot.create "villager" (Still "village/villager.png") Color.yellow (fun context _ ->
    Speech.say_as context [ "Hello, stranger!" ; "Please don't wake the guard." ];
    Speech.close context.board
  )

(* A guard with two states *)

let alarm : unit Channel.t = Channel.create "alarm"

let rec sleeping : unit Agent.State.blueprint = {
  (Agent.State.empty "Sleeping") with
    handlers = (fun () -> [
      Agent.State.on alarm (fun _ () -> Some (Agent.State.create marching ()))
    ])
}

and marching : unit Agent.State.blueprint = {
  (Agent.State.empty "Marching") with
    script = (fun { me ; _ } () ->
      Puppet.set_color me Color.red;
      for _ = 1 to 3 do
        List.iter (Walking.walk me) [ East ; East ; West ; West ]
      done;
      Puppet.set_color me Color.white;
      Agent.State.set_state (Agent.State.create sleeping ())
    )
}

let guard : Agent.agent_class = {
  name = "guard" ;
  sprite = Still "village/villager.png" ;
  color = Color.white ;
  speed = 0.5 ;
  initial_state = (fun () -> Agent.State.create sleeping ())
}

(* Sounds the alarm each time the player enters the region named "garden" *)

let garden : RegionAgent.region_agent_class =
  Trigger.create "garden" ~repeat:true (fun board _ ->
    board.send alarm ()
  )

let village : Bundle.t = {
  (Bundle.empty "village") with
    agent_classes = [ villager ; guard ] ;
    region_agent_classes = [ garden ]
}

let () =
  let board = "village.board" in
  if not (Sys.file_exists board) then
    Result.get_ok (BoardFile.save (GlobalBundle.starter_board ()) board);
  App.edit ~board ~asset_directories:[ "examples/village/images" ] [ global_bundle ; village ]
