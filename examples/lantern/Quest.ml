(** Keeps track of the player's progress, and brings the story to its conclusion *)

open Hyperzeux
module State = AmbientAgent.State

let fireflies : string list = [ "Ember" ; "Flicker" ; "Glimmer" ]
(** The name of each firefly *)

let lamps : string list = [ "lamp 1" ; "lamp 2" ; "lamp 3" ; "lamp 4" ]
(** The region containing each of the village's lamps, in the order that they light up *)

let shrine : RegionAgent.region_agent_class =
  (** Invites fireflies to settle down whenever the player visits *)
  Trigger.create "shrine" ~repeat:true (fun board _ ->
    board.send Firefly.gather ()
  )

let show_progress (board : BoardInterface.t) (found : int) : unit =
  Hud.show board (Printf.sprintf "Fireflies: %d of %d" found (List.length fireflies))

let introduce (board : BoardInterface.t) : unit =
  Script.wait_seconds 1.;
  Fun.protect ~finally:(fun () -> Speech.close board) (fun () ->
    Speech.say board [
      "The lantern of Hollow Hill has gone out, and" ;
      "the village lies in darkness." ;
      "" ;
      "(Press Space to continue.)"
    ];
    Speech.say board [ "Perhaps the elder knows what to do." ]
  )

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

let rec searching : int State.blueprint = {
  (* The data is the number of fireflies that have reached the shrine *)
  (State.empty "Searching") with
    script = (fun board found ->
      show_progress board found;
      if found = 0 then introduce board
    ) ;

    handlers = (fun found -> [
      State.on Firefly.perched (fun _ _ ->
        if found + 1 < List.length fireflies then
          Some (State.create searching (found + 1))
        else
          Some (State.create finished ())
      ) ;
      State.on Elder.ask_progress (fun board reply ->
        board.fulfil reply found;
        None
      )
    ])
}

and finished : unit State.blueprint = {
  (State.empty "Finished") with
    script = (fun board () ->
      Hud.show board "The lantern is lit!";
      conclude board
    ) ;

    handlers = (fun () -> [
      State.on Elder.ask_progress (fun board reply ->
        board.fulfil reply (List.length fireflies);
        None
      )
    ])
}

let ambient_agent_class : AmbientAgent.ambient_agent_class =
  { name = "quest" ; initial_state = (fun () -> State.create searching 0) }
