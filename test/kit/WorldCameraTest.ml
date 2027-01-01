open Property
open Sandbox

let world_viewport (board : Board.t) : CameraAgent.viewport =
  List.find (fun (v : CameraAgent.viewport) -> v.layer = WorldCamera.layer) (Board.viewports board)

let center (board : Board.t) : Vec2.t =
  (** The point of the layer that appears at the center of the screen *)
  let { pos ; scale ; _ } : CameraAgent.viewport = world_viewport board in
  Vec2.add pos (Vec2.scale (0.5 /. scale) screen_size)

let open_field (player : int * int) (classes : Agent.agent_class list) (others : Blueprint.agent list) : Board.t =
  let bp = blueprint [] (List.init 100 (fun _ -> String.make 100 '.')) ~paths:[ ("path", [ (40, 40) ; (60, 40) ; (60, 60) ]) ] in
  let x, y = player in
  Blueprint.add_agent bp { name = "player" ; agent_class = "player" ; color = Color.white ; position = pos x y ; speed = None };
  List.iter (Blueprint.add_agent bp) others;
  start [ GlobalBundle.create (module MaestroTest.Silence) ; { (Bundle.empty "test") with agent_classes = classes } ] bp

let distance (a : Vec2.t) (b : Vec2.t) : float =
  Float.hypot (a.x -. b.x) (a.y -. b.y)

let cases : unit Alcotest.test_case list = [
  example "the player is always exactly centered when there is room" (fun () ->
    let board = open_field (50, 50) [] [] in
    Board.step board [ Pressed Right ];
    for _ = 1 to 60 do
      run board 1;
      check_true "centered" (distance (center board) (Cell.center (Puppet.get_pos (puppet board "player")).cell) < 1e-6)
    done
  ) ;

  holds "nothing outside of the layer is displayed" (pair (int 0 99) (int 0 99)) ~count:30 (fun player ->
    let board = open_field player [] [] in
    run board 1;
    let { pos ; scale ; _ } : CameraAgent.viewport = world_viewport board in
    check_true "left and top" (pos.x >= 0. && pos.y >= 0.);
    check_true "right" (pos.x +. screen_size.x /. scale <= 100. *. Config.char_width_f);
    check_true "bottom" (pos.y +. screen_size.y /. scale <= 100. *. Config.char_height_f)
  ) ;

  example "a layer smaller than the screen is centered" (fun () ->
    let bp = blueprint [] [ "..." ; "..." ] in
    let board = start [ GlobalBundle.create (module MaestroTest.Silence) ] bp in
    check_true "centered" (distance (center board) { x = 12. ; y = 14. } < 1e-6)
  ) ;

  example "panning along a path moves smoothly, and then the camera returns to the player" (fun () ->
    let speed = 300. in
    let finished = ref false in
    let director = scripted "director" (fun { board ; _ } ->
      let player = (PuppetExternal.get_pos (board.get_puppet "player")).cell in
      CameraAcquisition.with_acquired board WorldCamera.channel (fun lease ->
        CameraAcquisition.perform_command board lease
          (WorldCamera.pan_along_path ~before:player ~after:player ~speed "path")
      );
      finished := true
    ) in
    let board = open_field (50, 50) [ director ] [
      { name = "director" ; agent_class = "director" ; color = Color.white ; position = pos 0 0 ; speed = None }
    ] in
    let farthest = ref 0. in
    let home = Cell.center { x = 50 ; y = 50 } in
    let previous = ref (center board) in
    while not !finished do
      run board 1;
      let current = center board in
      check_true "never jumps" (distance !previous current <= speed *. Config.seconds_per_tick +. 1e-3);
      farthest := Float.max !farthest (distance home current);
      previous := current
    done;
    check_true "went somewhere" (!farthest > 100.);
    run board 5;
    check_true "came back" (distance (center board) home < 1e-6);
    let x = fst (cell board "player") in
    Board.step board [ Pressed Right ];
    run board 30;
    check_true "follows the player again" (
      fst (cell board "player") > x && distance (center board) (Cell.center (Puppet.get_pos (puppet board "player")).cell) < 1e-6
    )
  )
]
