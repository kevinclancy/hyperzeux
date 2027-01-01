(** Chapter 5: an agent that the user controls, one step at a time *)

open Hyperzeux
module State = Agent.State

let rec standing : unit State.blueprint = {
  (State.empty "Standing") with
    on_key_pressed = (fun _ () key ->
      Option.map (fun d -> State.create hopping d) (Player.direction_of_key key)
    )
}

and hopping : Direction.t State.blueprint = {
  (State.empty "Hopping") with
    script = (fun { me ; _ } d ->
      ignore (Walking.try_walk me d);
      State.set_state (State.create standing ())
    )
}

let agent_class : Agent.agent_class =
  { Player.agent_class with
      name = "hopper" ;
      initial_state = (fun () -> State.create standing ()) }

let bundle : Bundle.t =
  { (Bundle.empty "hopper") with agent_classes = [ agent_class ] }

let board () : Blueprint.t =
  Sketch.board [
    "################" ;
    "#              #" ;
    "#      @       #" ;
    "#              #" ;
    "################"
  ] ~legend:[
    ('#', [ Scenery ("wall", Color.create 90 100 130 255) ]) ;
    ('@', [ Agent (Player.agent_name, agent_class) ])
  ]
