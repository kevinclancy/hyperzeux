let legend : (char * Sketch.symbol list) list =
  let firefly (name : string) : Sketch.symbol list =
    [ Agent (name, Firefly.agent_class) ; Waypoint (name ^ " home") ]
  in
  let lamp (n : int) : Sketch.symbol list =
    [ Sketch.tile "lamp_out" ; Region (Printf.sprintf "lamp %d" n) ]
  in
  [
    (* Scenery *)
    ('T', [ Sketch.tile "tree" ]) ;
    ('~', [ Sketch.tile "water" ]) ;
    ('r', [ Sketch.tile "rock" ]) ;
    ('*', [ Sketch.tile "berries" ]) ;
    ('#', [ Sketch.tile "palisade" ]) ;
    ('^', [ Sketch.tile "thatch" ]) ;
    ('H', [ Sketch.tile "house_wall" ]) ;
    ('=', [ Sketch.tile "window" ]) ;
    ('D', [ Sketch.tile "door" ]) ;
    (':', [ Sketch.tile "path" ]) ;
    (',', [ Scenery ("plant_1", Color.create 60 130 70 255) ]) ;

    (* The village *)
    ('@', [ Agent (Player.agent_name, Traveler.agent_class) ]) ;
    ('E', [ Agent ("Elder", Elder.agent_class) ]) ;
    ('L', [ Sketch.tile "lantern_out" ; Region "lantern" ]) ;
    ('S', [ Sketch.tile "shrine" ]) ;
    ('A', [ Waypoint "Ember perch" ]) ;
    ('B', [ Waypoint "Flicker perch" ]) ;
    ('C', [ Waypoint "Glimmer perch" ]) ;
    ('{', [ Region "shrine" ]) ;
    ('}', [ Region "shrine" ]) ;
    ('1', lamp 1) ;
    ('2', lamp 2) ;
    ('4', lamp 3) ;
    ('3', lamp 4) ;

    (* The meadow *)
    ('g', firefly "Ember") ;

    (* The goblin's woods *)
    ('f', firefly "Flicker") ;
    ('w', [ Agent ("Goblin", Goblin.agent_class) ; Waypoint "goblin west" ]) ;
    ('e', [ Waypoint "goblin east" ]) ;
    ('(', [ Region Goblin.territory ]) ;
    (')', [ Region Goblin.territory ]) ;

    (* The grove *)
    ('h', firefly "Glimmer") ;
    ('G', [ Sketch.tile "gate" ; Region Grove.gate ]) ;
    ('_', [ Sketch.tile "plate" ; Region "grove plate" ]) ;
    ('o', [ Agent ("Boulder", Boulder.agent_class) ; Waypoint Boulder.home ]) ;
    ('/', [ Agent ("Lever", Grove.lever) ])
  ]
