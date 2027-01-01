(** The village elder, who gives advice *)

open Hyperzeux
module State = Agent.State

let channel : unit AgentAcquisition.channel = AgentAcquisition.create "elder"
(** The address for acquiring the elder, who is available whenever she isn't talking *)

let ask_progress : int Reply.t Channel.t =
  Channel.create "ask_progress" ~expected_subscribers:1
(** Asks how many fireflies have reached the shrine *)

let advice (found : int) : string list =
  match found with
  | 0 ->
    [ "Three fireflies once lived in the lantern." ;
      "Walk into one, and it will follow you." ;
      "Then bring it here to the shrine." ]
  | 1 ->
    [ "One is home! Beware of the goblin in the" ;
      "northern woods. If he catches you, your" ;
      "fireflies will scatter." ]
  | _ ->
    [ "Only one left! If the grove is shut, find" ;
      "something heavy to put on the plate." ]

let rec waiting : unit State.blueprint = {
  (State.empty "Waiting") with
    on_event = (fun _ () (Bumped_by other) ->
      if PuppetExternal.get_name other = Player.agent_name then
        Some (State.create talking ())
      else
        None
    ) ;

    handlers = (fun () -> [
      AgentAcquisition.handler channel () ~return_state:(fun () -> State.create waiting ())
    ])
}

and talking : unit State.blueprint = {
  (State.empty "Talking") with
    script = (fun ({ board ; _ } as context) () ->
      let reply = Reply.create () in
      board.send ask_progress reply;
      Speech.say_as context (advice (Script.await reply));
      Speech.close board;
      State.set_state (State.create waiting ())
    )
}

let agent_class : Agent.agent_class = {
  name = "elder" ;
  sprite = Still (Scenery.image "elder") ;
  color = Color.create 220 190 255 255 ;
  speed = 0.4 ;
  initial_state = (fun () -> State.create waiting ())
}
