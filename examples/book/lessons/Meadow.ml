(** Chapter 3: scenery of our own, and a board drawn using characters *)

open Hyperzeux

let static_objects : StaticObject.t list = [
  StaticObject.create "tree" "book/tree.png" ~traversable:false ;
  StaticObject.create "water" "book/water.png" ~traversable:false ;
  StaticObject.create "sign" "book/sign.png" ~traversable:false
]

let bundle : Bundle.t =
  { (Bundle.empty "meadow") with static_objects }

let green : Color.t = Color.create 80 200 90 255

let legend : (char * Sketch.symbol list) list = [
  ('T', [ Sketch.tile "tree" ]) ;
  ('~', [ Sketch.tile "water" ]) ;
  ('!', [ Sketch.tile "sign" ]) ;
  (',', [ Scenery ("plant_1", green) ]) ;
  ('@', [ Sketch.player ])
]

let board () : Blueprint.t =
  Sketch.board ~legend [
    "TTTTTTTTTTTTTTTTTTTTTTTTTTTT" ;
    "T     ,      TT        ,   T" ;
    "T  ,       ,      ~~~      T" ;
    "T     @         ~~~~~~~  , T" ;
    "T          !    ~~~~~~~    T" ;
    "T ,                ~~~     T" ;
    "TT       ,   T         ,   T" ;
    "TTTTTTTTTTTTTTTTTTTTTTTTTTTT"
  ]
