(** Checks the answers to the book's exercises *)

open Hyperzeux
open Lessons
open Test_support

let wall : char * Sketch.symbol list =
  ('#', [ Scenery ("wall", Color.white) ])

let bump (pilot : Pilot.t) (name : string) : unit =
  let { x ; y } : Cell.t = (Pilot.position pilot name).cell in
  Pilot.walk_to pilot (x - 1) y;
  Pilot.tap pilot Right

let color (pilot : Pilot.t) (name : string) : Color.t =
  Puppet.get_color (Pilot.puppet pilot name)

let cases : unit Alcotest.test_case list = [
  Property.example "chapter 4: the wanderer wanders" (fun () ->
    let bundle = { (Bundle.empty "test") with agent_classes = [ Solutions.wanderer ] } in
    let pilot =
      Pilot.start [ global_bundle ; bundle ]
        (Sketch.board [ "##########" ; "#        #" ; "#   w    #" ; "#        #" ; "##########" ]
          ~legend:[ wall ; ('w', [ Agent ("w", Solutions.wanderer) ]) ])
    in
    let visited = Hashtbl.create 10 in
    for _ = 1 to 200 do
      Hashtbl.replace visited (Pilot.position pilot "w") ();
      Pilot.run pilot 20
    done;
    Property.check_true "it visits many places" (Hashtbl.length visited > 10)
  ) ;

  Property.example "chapter 5: the grump forgives" (fun () ->
    let grump = Solutions.forgiving_grump in
    let bundle = { (Bundle.empty "test") with agent_classes = [ grump ] } in
    let pilot =
      Pilot.start [ global_bundle ; bundle ]
        (Sketch.board [ "##########" ; "# @   g  #" ; "##########" ]
          ~legend:[ wall ; ('@', [ Sketch.player ]) ; ('g', [ Agent ("g", grump) ]) ])
    in
    let expect (expected : Color.t) : unit =
      bump pilot "g";
      Property.check_true "his color" (Color.equal (color pilot "g") expected);
      Pilot.run pilot 70
    in
    expect Color.yellow;
    expect Color.yellow;
    expect Color.red;
    Pilot.run pilot 700;
    expect Color.yellow
  ) ;

  Property.example "chapter 7: the careful lamp needs both levers" (fun () ->
    let bundle =
      { (Bundle.empty "test") with agent_classes = [ Solutions.named_lever ; Solutions.careful_lamp ] }
    in
    let pilot =
      Pilot.start [ global_bundle ; bundle ]
        (Sketch.board [ "############" ; "#     *    #" ; "# @        #" ; "#   a    b #" ; "############" ]
          ~legend:[
            wall ;
            ('@', [ Sketch.player ]) ;
            ('*', [ Agent ("lamp", Solutions.careful_lamp) ]) ;
            ('a', [ Agent ("a", Solutions.named_lever) ]) ;
            ('b', [ Agent ("b", Solutions.named_lever) ])
          ])
    in
    let is_lit () : bool = Color.equal (color pilot "lamp") Color.yellow in
    bump pilot "a";
    Property.check_true "one lever isn't enough" (not (is_lit ()));
    bump pilot "b";
    Property.check_true "two levers are" (is_lit ());
    bump pilot "a";
    Property.check_true "off again" (not (is_lit ()))
  ) ;

  Property.example "chapter 8: the doorway closes" (fun () ->
    let bundle = { (Bundle.empty "test") with region_agent_classes = [ Solutions.trapdoor ] } in
    let pilot =
      Pilot.start [ global_bundle ; bundle ]
        (Sketch.board [ "##########" ; "#  #     #" ; "#@ dt    #" ; "#  #     #" ; "##########" ]
          ~legend:[
            wall ; ('@', [ Sketch.player ]) ; ('d', [ Region "doorway" ]) ; ('t', [ Region "threshold" ])
          ])
    in
    Pilot.walk_to pilot 6 2;
    Pilot.run pilot 60;
    Property.check_true "closed" (not (Pilot.is_open pilot { x = 3 ; y = 2 }))
  ) ;

  Property.example "chapter 10: the title screen goes away" (fun () ->
    let bundle = { (Bundle.empty "test") with camera_classes = [ Solutions.title_screen ] } in
    let bp = GlobalBundle.starter_board () in
    Blueprint.add_layer bp "title" (TileGrid.create ~width:60 ~height:20 { object_name = "empty" ; color = Color.white });
    let pilot = Pilot.start [ global_bundle ; bundle ] bp in
    let is_showing () : bool =
      List.exists (fun (v : CameraAgent.viewport) -> v.layer = "title") (Board.viewports pilot.board)
    in
    Property.check_true "at first" (is_showing ());
    Pilot.tap pilot Space;
    Property.check_true "after pressing Space" (not (is_showing ()))
  ) ;

  Property.example "chapter 11: the actors walk at the same time" (fun () ->
    let a, b = (AgentAcquisition.create "a", AgentAcquisition.create "b") in
    let actor_a, actor_b = (Solutions.actor "a" a, Solutions.actor "b" b) in
    let finished = ref false in
    let director =
      Trigger.create "stage" (fun board _ ->
        Solutions.assemble board [ (a, "left") ; (b, "right") ];
        finished := true
      )
    in
    let bundle =
      { (Bundle.empty "test") with agent_classes = [ actor_a ; actor_b ] ; region_agent_classes = [ director ] }
    in
    let pilot =
      Pilot.start [ global_bundle ; bundle ]
        (Sketch.board [ "####################" ; "#l            a    #" ; "#r            b    #" ; "#     @s           #" ; "####################" ]
          ~legend:[
            wall ;
            ('@', [ Sketch.player ]) ;
            ('s', [ Region "stage" ]) ;
            ('a', [ Agent ("a", actor_a) ]) ;
            ('b', [ Agent ("b", actor_b) ]) ;
            ('l', [ Waypoint "left" ]) ;
            ('r', [ Waypoint "right" ])
          ])
    in
    Pilot.tap pilot Right;
    Pilot.run pilot 60;
    Property.check_true "both are on their way" (
      (Pilot.position pilot "a").cell.x < 13 && (Pilot.position pilot "b").cell.x < 13 && not !finished
    );
    Pilot.wait_for pilot "the actors arrive" (fun () -> !finished);
    Pilot.run pilot 5;
    Alcotest.(check string) "released" "Idle" (Pilot.state pilot "a")
  )
]
