(** Chapter 8: somebody who knows their way around *)

open Hyperzeux

let rounds : string list = [ "bakery" ; "well" ; "gatehouse" ]
(** The waypoints that the courier visits *)

let courier : Agent.agent_class =
  Robots.scripted "courier" "book/villager.png" Color.yellow (fun context ->
    while true do
      List.iter (fun stop ->
        Walking.walk_to context stop;
        Script.wait_seconds 2.
      ) rounds
    done
  )

let bundle : Bundle.t =
  { (Bundle.empty "courier") with agent_classes = [ courier ] }

let board () : Blueprint.t =
  Sketch.board [
    "############################" ;
    "#         #                #" ;
    "#  b      #       ####     #" ;
    "#         #       #  #  w  #" ;
    "#    c            #  #     #" ;
    "#                 ####     #" ;
    "#  @      #                #" ;
    "#         #          g     #" ;
    "############################"
  ] ~legend:[
    ('#', [ Scenery ("checkered_wall", Color.create 150 110 80 255) ]) ;
    ('@', [ Sketch.player ]) ;
    ('c', [ Agent ("courier", courier) ]) ;
    ('b', [ Waypoint "bakery" ]) ;
    ('w', [ Waypoint "well" ]) ;
    ('g', [ Waypoint "gatehouse" ])
  ]
