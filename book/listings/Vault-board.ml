let board () : Blueprint.t =
  let brown = Color.create 150 110 80 255 in
  Sketch.board [
    "############################" ;
    "#                 #        #" ;
    "#                 #  1     #" ;
    "#  @     o        G     2  #" ;
    "#                 #  3     #" ;
    "#             _   #        #" ;
    "#                 #        #" ;
    "############################"
  ] ~legend:[
    ('#', [ Scenery ("checkered_wall", brown) ]) ;
    ('@', [ Sketch.player ]) ;
    ('o', [ Agent ("boulder", boulder) ]) ;
    ('G', [ Sketch.tile "gate" ; Region gate ]) ;
    ('_', [ Sketch.tile "plate" ; Region "plate" ]) ;
    ('1', [ Sketch.tile "coin" ; Region "coin 1" ]) ;
    ('2', [ Sketch.tile "coin" ; Region "coin 2" ]) ;
    ('3', [ Sketch.tile "coin" ; Region "coin 3" ])
  ]
