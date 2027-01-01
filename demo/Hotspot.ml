(** A cutscene that plays when the player walks near the ruffian *)

open Hyperzeux

let cutscene (board : BoardInterface.t) (player : PuppetExternal.t) : unit =
  AgentAcquisition.with_acquired board Ruffian.channel (fun ruffian ->
    CameraAcquisition.with_acquired board WorldCamera.channel (fun camera ->
      (* The game still works if this file doesn't exist, but it will be silent *)
      Music.play board "music/Mono.mp3";
      Speech.say board [
        "the moment you walk near the ruffian" ;
        "he cowers in fear"
      ];
      AgentAcquisition.perform_command board ruffian (fun context () ->
        Speech.say_as context [
          "Heellllp! A stranger! Leafy!" ;
          "Help me leafy!"
        ];
        Speech.close board;
        Walking.walk_to context Ruffian.hiding_place
      );
      Speech.say board [
        "The ruffian relaxes as he approaches" ;
        "the tuft of grass."
      ];
      Speech.close board;
      let player_cell = (PuppetExternal.get_pos player).cell in
      CameraAcquisition.perform_command board camera
        (WorldCamera.pan_along_path "path1" ~speed:70. ~before:player_cell ~after:player_cell);
      Music.fade_out board 2.
    )
  )

let region_agent_class : RegionAgent.region_agent_class =
  Trigger.create "Hotspot" cutscene
