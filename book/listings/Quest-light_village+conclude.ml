let light_village (board : BoardInterface.t) : unit =
  (** Lights the lantern, followed by each lamp *)
  Scenery.replace board "lantern" "lantern";
  List.iter (fun lamp ->
    Script.wait_seconds 0.8;
    Scenery.replace board lamp "lamp_lit"
  ) lamps

let conclude (board : BoardInterface.t) : unit =
  (** The cutscene at the end of the game *)
  AgentAcquisition.with_acquired board Elder.channel (fun elder ->
    CameraAcquisition.with_acquired board WorldCamera.channel (fun camera ->
      let player = (PuppetExternal.get_pos (board.get_puppet Player.agent_name)).cell in
      let tour =
        CameraAcquisition.send_command board camera
          (WorldCamera.pan_along_path "village tour" ~speed:90. ~before:player ~after:player)
      in
      light_village board;
      Script.await tour;
      AgentAcquisition.perform_command board elder (fun context () ->
        Speech.say_as context [ "Look! The lantern burns again!" ; "Thank you, traveler." ]
      );
      Speech.say board [ "            T H E   E N D" ];
      Speech.close board
    )
  )
