(** Chapter 9: an overheard conversation *)

open Hyperzeux

let bystander (name : string) (color : Color.t) : Agent.agent_class =
  (** Somebody who just stands there *)
  {
    name ;
    sprite = Still "book/villager.png" ;
    color ;
    speed = 0.5 ;
    initial_state = (fun () -> Agent.State.create (Agent.State.empty "Standing") ())
  }

let eavesdrop : RegionAgent.region_agent_class =
  Trigger.create "earshot" ~repeat:true (fun board _ ->
    let say (name : string) : string list -> unit =
      Speech.say board ~speaker:(board.get_puppet name)
    in
    Speech.say board [ "You overhear a conversation." ];
    say "Ada" [ "Did you hear? The lever in the cellar" ; "has been pulled forty times." ];
    say "Bea" [ "Forty! What does it even do?" ];
    say "Ada" [ "Nothing, as far as I can tell." ];
    Speech.close board
  )

let bundle : Bundle.t = {
  (Bundle.empty "gossip") with
    agent_classes = [ bystander "ada" Color.yellow ; bystander "bea" Color.skyblue ] ;
    region_agent_classes = [ eavesdrop ]
}

let board () : Blueprint.t =
  Sketch.board [
    "################################################" ;
    "#                          <                   #" ;
    "#                              a b             #" ;
    "#                                              #" ;
    "#        @                                     #" ;
    "#                                      >       #" ;
    "#                                              #" ;
    "#                                              #" ;
    "#                                              #" ;
    "################################################"
  ] ~legend:[
    ('#', [ Scenery ("checkered_wall", Color.create 120 130 90 255) ]) ;
    ('@', [ Sketch.player ]) ;
    ('a', [ Agent ("Ada", bystander "ada" Color.yellow) ]) ;
    ('b', [ Agent ("Bea", bystander "bea" Color.skyblue) ]) ;
    ('<', [ Region "earshot" ]) ;
    ('>', [ Region "earshot" ])
  ]
