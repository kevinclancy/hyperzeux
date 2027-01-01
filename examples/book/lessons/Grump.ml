(** Chapter 5: a neighbor whose patience runs out *)

open Hyperzeux
module State = Agent.State

let patience = 3
(** How many times the grump can be bumped into before he has had enough *)

let refuge = "peace and quiet"
(** The waypoint where the grump goes to be alone *)

let rec dozing : int State.blueprint = {
  (* The data is the number of times that he has been woken up *)
  (State.empty "Dozing") with
    on_event = (fun _ bumps (Bumped_by _) ->
      if bumps + 1 < patience then
        Some (State.create grumbling (bumps + 1))
      else
        Some (State.create leaving ())
    )
}

and grumbling : int State.blueprint = {
  (State.empty "Grumbling") with
    script = (fun { me ; _ } bumps ->
      Puppet.set_color me (if bumps = 1 then Color.yellow else Color.red);
      Script.wait_seconds 1.;
      Puppet.set_color me Color.white;
      State.set_state (State.create dozing bumps)
    )
}

and leaving : unit State.blueprint = {
  (State.empty "Leaving") with
    script = (fun context () ->
      Speech.say_as context [ "That does it! I'm going to go" ; "nap somewhere else." ];
      Speech.close context.board;
      Walking.walk_to context refuge;
      State.set_state (State.create dozing 0)
    )
}

let agent_class : Agent.agent_class = {
  name = "grump" ;
  sprite = Still "book/villager.png" ;
  color = Color.white ;
  speed = 0.6 ;
  initial_state = (fun () -> State.create dozing 0)
}

let bundle : Bundle.t =
  { (Bundle.empty "grump") with agent_classes = [ agent_class ] }

let board () : Blueprint.t =
  Sketch.board [
    "############################" ;
    "#                #         #" ;
    "#                #         #" ;
    "#  @      g      #    z    #" ;
    "#                          #" ;
    "#                #         #" ;
    "############################"
  ] ~legend:[
    ('#', [ Scenery ("checkered_wall", Color.create 150 110 80 255) ]) ;
    ('@', [ Sketch.player ]) ;
    ('g', [ Agent ("Mr. Grump", agent_class) ]) ;
    ('z', [ Scenery ("plant_2", Color.green) ; Waypoint refuge ])
  ]
