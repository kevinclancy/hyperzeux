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
