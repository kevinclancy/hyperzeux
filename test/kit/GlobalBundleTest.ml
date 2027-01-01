open Property

let cases : unit Alcotest.test_case list = [
  example "the bundle is self-consistent" (fun () ->
    let catalog = Catalog.of_bundles [ GlobalBundle.create (module MaestroTest.Silence) ] in
    let is_defined (name : string) : bool = Option.is_some (Catalog.StaticObjects.find_opt catalog.static_objects name) in
    check_true "empty" (is_defined Catalog.empty_object_name);
    String.iter (fun c -> check_true "characters" (is_defined (AsciiFont.object_for_char c))) "Hello, world! ~\n\255";
    List.iter (fun n -> List.iter (fun e -> List.iter (fun s -> List.iter (fun w ->
      check_true "line pieces" (is_defined (LineStyle.piece GlobalBundle.double_line ~n ~e ~s ~w))
    ) [ true ; false ]) [ true ; false ]) [ true ; false ]) [ true ; false ]
  ) ;

  example "the starter board can be played, and has everything that speech requires" (fun () ->
    let messenger = Sandbox.scripted "messenger" (fun { board ; _ } -> Speech.say board [ "hi" ]) in
    let blueprint = GlobalBundle.starter_board () in
    Blueprint.add_agent blueprint {
      name = "messenger" ; agent_class = "messenger" ; color = Color.white ; position = Sandbox.pos 0 0 ; speed = None
    };
    let bundles = [
      GlobalBundle.create (module MaestroTest.Silence) ; { (Bundle.empty "test") with agent_classes = [ messenger ] }
    ] in
    let board = Sandbox.start bundles blueprint in
    Sandbox.run board 10;
    Alcotest.(check int) "both cameras are on" 2 (List.length (Board.viewports board))
  )
]
