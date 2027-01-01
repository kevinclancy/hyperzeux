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
