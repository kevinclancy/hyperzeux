(** Chapter 6: what happens when agents follow each other too closely *)

open Hyperzeux

let marcher : Agent.agent_class =
  Robots.scripted "marcher" "book/robot.png" Color.white (fun { me ; _ } ->
    while true do
      Walking.walk me East
    done
  )

let rival : Agent.agent_class =
  Robots.scripted "rival" "book/villager.png" Color.white (fun { me ; _ } ->
    let east, west = (Direction.East, Direction.West) in
    (* Whoever starts on the left walks east, and vice versa *)
    Walking.walk me (if Puppet.get_name me = "left" then east else west)
  )

let bundle : Bundle.t =
  { (Bundle.empty "conga") with agent_classes = [ marcher ; rival ] }

let board () : Blueprint.t =
  Sketch.board [
    "##############################" ;
    "#                            #" ;
    "#  12345                     #" ;
    "#                            #" ;
    "#           l r              #" ;
    "#                            #" ;
    "#      @                     #" ;
    "##############################"
  ] ~legend:([
    ('#', [ Scenery ("wall", Color.create 90 100 130 255) ] : char * Sketch.symbol list) ;
    ('@', [ Sketch.player ]) ;
    ('l', [ Agent ("left", rival) ]) ;
    ('r', [ Agent ("right", rival) ])
  ] @ List.map (fun c : (char * Sketch.symbol list) -> (c, [ Agent (String.make 1 c, marcher) ]))
        [ '1' ; '2' ; '3' ; '4' ; '5' ])
