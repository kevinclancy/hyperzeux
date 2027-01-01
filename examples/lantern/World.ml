(** The board that the game takes place on *)

open Hyperzeux

let picture : string list = [
  "TTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTT" ;
  "TTTTTTTTTTTTTTTTTTTTTTTTTTT    T       TTT (    T       T          T TTT" ;
  "TT####################TTT  ,          TT       T             T        TT" ;
  "TT#                  #TT       ~~~~      T  w             ,        T  TT" ;
  "TT# ^^^^^     ^^^^^  #T      ~~~~~~~~  ,             T           e    TT" ;
  "TT# ^^^^^     ^^^^^  #    ,  ~~~~~~~~        T    f         T        TTT" ;
  "TT# H=D=H     H=D=H  #       ~~~~~~~                  T              TTT" ;
  "TT#   :         :    #    g    ~~~     T    ,      T          T     TTTT" ;
  "TT# 1 ::::{::::::  2 #                 TTT       T       T     ,    )TTT" ;
  "TT#      : B :       #   ,      T    TTTTTTTT TTTTTTT    TTTTTTTTTTTTTTT" ;
  "TT#     : ALC :      :                 TTT        TTT    TTT    TT TTTTT" ;
  "TT#     :  S E:::::::::::::::::::::::::::::::::::::::::::       r   TTTT" ;
  "TT# 3    :::::}    4 :                                       ,       TTT" ;
  "TT#         :        #     T     ,        T        r                  TT" ;
  "TT# ^^^^^   :  ^^^^^ #                                        o       TT" ;
  "TT# ^^^^^   :  ^^^^^ #  ,        T                T          T     _  TT" ;
  "TT# H=D=H   :  H=D=H #                  ,                          ,  TT" ;
  "TT#   :     :    :   #TT               ########GGG########         /  TT" ;
  "TT#   :::::::::::    #TTT        T     #                 #   r       TTT" ;
  "TT#                  #TT    ,          #   ,             #TT     T  TTTT" ;
  "TT####    @      #####T                #          *   h  #TTTTTTTTTTTTTT" ;
  "TTTTTT           TTTTTTT    T     T    #    *            #TTTTTTTTTTTTTT" ;
  "TTTTTTTTT    ,  TTTTTTTTTT    ,       T#            *    #TTTTTTTTTTTTTT" ;
  "TTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTTT##################TTTTTTTTTTTTTT"
]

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

let create () : Blueprint.t =
  let bp = Sketch.board ~legend picture in
  Hud.add_to bp;
  Blueprint.add_ambient_agent bp {
    name = "Quest" ;
    agent_class = Quest.ambient_agent_class.name
  };
  Blueprint.add_path bp "village tour" {
    description = "Visits each lamp at the end of the game" ;
    nodes = [
      { x = 11 ; y = 9 } ; { x = 5 ; y = 7 } ; { x = 18 ; y = 7 } ;
      { x = 18 ; y = 13 } ; { x = 5 ; y = 13 }
    ]
  };
  bp
