(** Takes the screenshots used in the book, by playing the example games and driving the editor.

    usage: screenshots DIRECTORY. Run it from the root of the project. *)

open Hyperzeux
module Runtime = Hyperzeux_runtime
module Input = Runtime.Input

let asset_directories : string list =
  (* Absolute, because we will change the current directory later *)
  List.map (Filename.concat (Sys.getcwd ())) [ "examples/book/images" ; "examples/lantern/images" ; "demo/images" ]

let set_size (width : int) (height : int) : unit =
  Raylib.set_window_size width height

let draw (f : unit -> unit) : unit =
  (** Draws a frame twice, so that it ends up in both of the buffers that the window alternates between *)
  for _ = 1 to 2 do
    Raylib.begin_drawing ();
    Raylib.clear_background Raylib.Color.black;
    f ();
    Raylib.end_drawing ()
  done

(* Photographing games *)

type show = {
  pilot : Pilot.t ;
  photo : ?cells:(int * int * int * int) -> string -> unit ;
  (** [photo ?cells name] takes a picture of the game. [cells] selects part of the world: the columns and rows of its
      first and last cells. *)
}

let show ?(size : int * int = (1280, 800)) (bundles : Bundle.t list) (bp : Blueprint.t) (f : show -> unit) : unit =
  (** Starts a game, and lets [f] play it and take pictures of it *)
  let width, height = size in
  set_size width height;
  let screen_size : Vec2.t = { x = Float.of_int width ; y = Float.of_int height } in
  let pilot = Pilot.start ~screen_size bundles bp in
  let assets = Runtime.Assets.create ~directories:asset_directories pilot.catalog.ascii_fonts in
  let renderer = Runtime.BoardRenderer.create assets pilot.catalog pilot.board in
  let area_of_cells ((left, top, right, bottom) : int * int * int * int) : Photo.area =
    let is_world (v : CameraAgent.viewport) : bool = String.equal v.layer WorldCamera.layer in
    let { pos ; scale ; _ } : CameraAgent.viewport = List.find is_world (Board.viewports pilot.board) in
    let on_screen (x : int) (y : int) : int * int =
      (Float.to_int ((Float.of_int (x * Config.char_width) -. pos.x) *. scale),
       Float.to_int ((Float.of_int (y * Config.char_height) -. pos.y) *. scale))
    in
    let x1, y1 = on_screen left top in
    let x2, y2 = on_screen (right + 1) (bottom + 1) in
    let clamp (high : int) (n : int) : int = max 0 (min high n) in
    let x1, x2, y1, y2 = (clamp width x1, clamp width x2, clamp height y1, clamp height y2) in
    { left = x1 ; top = y1 ; width = x2 - x1 ; height = y2 - y1 }
  in
  let photo ?(cells : (int * int * int * int) option) (name : string) : unit =
    draw (fun () -> Runtime.BoardRenderer.draw renderer);
    Photo.save ?area:(Option.map area_of_cells cells) name
  in
  f { pilot ; photo };
  List.iter (fun image -> Printf.eprintf "missing image: %s\n" image) (Runtime.Assets.missing assets);
  Board.stop pilot.board;
  Runtime.BoardRenderer.unload renderer;
  Runtime.Assets.unload assets

let show_lesson ?(size : (int * int) option) (name : string) (f : show -> unit) : unit =
  let lesson = Option.get (Lessons.Contents.find name) in
  show ?size lesson.bundles (lesson.board ()) f

(* Photographing the editor *)

type editor = {
  frame : Input.t -> unit ;
  (** Draws a single frame *)

  idle : float -> float -> unit ;
  (** Moves the mouse somewhere, and waits for everything to settle *)
}

let edit ?(size : int * int = (1280, 800)) (file : string) (bundles : Bundle.t list) (bp : Blueprint.t)
         (f : editor -> unit) : unit =
  (** Opens a board in the editor, as if it had been loaded from [file], and lets [f] use it *)
  let width, height = size in
  set_size width height;
  let catalog = Catalog.of_bundles bundles in
  let assets = Runtime.Assets.create ~directories:asset_directories catalog.ascii_fonts in
  let editor = Runtime.Editor.create assets catalog in
  Result.get_ok (BoardFile.save bp file);
  Result.get_ok (Runtime.Editor.open_file editor file);
  Sys.remove file;
  let frame (input : Input.t) : unit =
    Raylib.begin_drawing ();
    ignore (Runtime.Editor.frame editor input 0.016);
    Raylib.end_drawing ()
  in
  let idle (x : float) (y : float) : unit =
    for _ = 1 to 2 do frame { Input.nothing with mouse = { x ; y } } done
  in
  idle 10. 10.;
  f { frame ; idle };
  Runtime.Editor.unload editor;
  Runtime.Assets.unload assets

let press ?(control : bool = false) ?(alt : bool = false) ?(mouse : Vec2.t = Input.nothing.mouse) (editor : editor)
          (key : Raylib.Key.t) : unit =
  editor.frame { Input.nothing with pressed = (fun k -> k = key) ; control ; alt ; mouse }

let click (editor : editor) (x : float) (y : float) : unit =
  editor.frame { Input.nothing with mouse = { x ; y } ; left_pressed = true ; left_down = true };
  editor.idle x y

let drag (editor : editor) (points : (float * float) list) : unit =
  (** Draws a line through each of the given points *)
  List.iteri (fun i (x, y) ->
    editor.frame { Input.nothing with mouse = { x ; y } ; left_pressed = i = 0 ; left_down = true }
  ) points;
  editor.frame Input.nothing

let type_text (editor : editor) (typed : string) : unit =
  editor.frame { Input.nothing with typed }

let zoom (editor : editor) (x : float) (y : float) (notches : int) : unit =
  for _ = 1 to abs notches do
    editor.frame { Input.nothing with mouse = { x ; y } ; wheel = Float.of_int (compare notches 0) }
  done

(* Chapter 1 *)

let hello : Bundle.t =
  (** The same as examples/book/hello/main.ml *)
  let greeter =
    BumpBot.create "greeter" (Still "global/characters/person_south_recon.png") Color.yellow (fun context _ ->
      Speech.say_as context [ "Hello, stranger!" ; "Nice night for a walk." ];
      Speech.close context.board
    )
  in
  { (Bundle.empty "hello") with agent_classes = [ greeter ] }

let photograph_hello () : unit =
  let bundles = [ global_bundle ; hello ] in
  edit "hello.board" bundles (GlobalBundle.starter_board ()) (fun editor ->
    editor.idle 400. 300.;
    Photo.save "hello-empty";
    press editor Two ~control:true;
    press editor Period;
    zoom editor 380. 260. 8;
    editor.idle 560. 330.;
    click editor 560. 330.;
    for _ = 1 to String.length "greeter" do press editor Backspace done;
    type_text editor "Bob";
    editor.idle 560. 330.;
    Photo.save "hello-name"
  );
  let bp = GlobalBundle.starter_board () in
  Blueprint.add_agent bp {
    name = "Bob" ; agent_class = "greeter" ; color = Color.yellow ;
    position = Position.make WorldCamera.layer 47 17 ; speed = None
  };
  show bundles bp (fun { pilot ; photo } ->
    for _ = 1 to 4 do Pilot.tap pilot Right done;
    Pilot.run pilot 10;
    photo "hello-play"
  )

(* Chapter 2 *)

let photograph_editor () : unit =
  let bundles = [ global_bundle ; hello ] in
  let bp = GlobalBundle.starter_board () in
  edit "hello.board" bundles bp (fun editor ->
    let notches = 10 in
    zoom editor 300. 260. notches;
    (* A house, with a door on its south side *)
    press editor Six ~control:true;
    drag editor [ (350., 330.) ; (350., 130.) ; (760., 130.) ; (760., 470.) ; (620., 470.) ];
    drag editor [ (350., 330.) ; (350., 470.) ; (520., 470.) ];
    editor.idle 520. 470.;
    Photo.save "editor-lines";
    press editor Five ~control:true;
    click editor 420. 320.;
    type_text editor "Home sweet home";
    editor.idle 420. 320.;
    Photo.save "editor-text";
    press editor Escape;
    press editor O ~control:true;
    type_text editor "pl";
    editor.idle 10. 10.;
    Photo.save "editor-search";
    press editor Enter;
    List.iter (fun (x, y) -> click editor x y)
      [ (200., 200.) ; (150., 350.) ; (270., 540.) ; (880., 330.) ; (820., 560.) ; (460., 610.) ; (120., 600.) ; (690., 70.) ];
    editor.idle 880. 480.;
    Photo.save "editor-objects";
    press editor F1;
    editor.idle 400. 300.;
    Photo.save "editor-help"
  );
  edit ~size:(1400, 800) "lantern.board" Lantern.Game.bundles (Lantern.World.create ()) (fun editor ->
    zoom editor 0. 0. 5;
    let photograph (key : Raylib.Key.t) (name : string) : unit =
      press editor key ~control:true;
      editor.idle 700. 760.;
      Photo.save name
    in
    photograph Seven "editor-layers";
    photograph Eight "editor-waypoints";
    photograph Three "editor-regions";
    photograph Nine "editor-paths";
    photograph Four "editor-ambient"
  )

(* Chapters 3 to 10 *)

let photograph_lessons () : unit =
  show_lesson "meadow" (fun { photo ; _ } -> photo "meadow" ~cells:(0, 0, 27, 7));

  show_lesson "robots" (fun { pilot ; photo } ->
    Pilot.run pilot 100;
    photo "robots" ~cells:(0, 0, 27, 9)
  );

  show_lesson "grump" (fun { pilot ; photo } ->
    let bump () : unit =
      let { x ; y } : Cell.t = (Pilot.position pilot "Mr. Grump").cell in
      Pilot.walk_to pilot (x - 1) y;
      Pilot.tap pilot Right
    in
    let cells = (5, 2, 13, 4) in
    bump ();
    photo "grump-1" ~cells;
    Pilot.run pilot 70;
    bump ();
    photo "grump-2" ~cells;
    Pilot.run pilot 70;
    bump ();
    Pilot.run pilot 10;
    photo "grump-speech";
    Pilot.read_speech pilot;
    Pilot.run pilot 75;
    photo "grump-3" ~cells:(0, 0, 27, 6)
  );

  show_lesson "conga" (fun { pilot ; photo } ->
    photo "conga-0" ~cells:(1, 2, 16, 2);
    for step = 1 to 6 do
      Pilot.run pilot 12;
      photo (Printf.sprintf "conga-%d" step) ~cells:(1, 2, 16, 2)
    done
  );

  show_lesson "levers" (fun { pilot ; photo } ->
    let cells = (0, 0, 27, 7) in
    photo "levers-off" ~cells;
    let pull () : unit =
      let { x ; y } : Cell.t = (Pilot.position pilot "lever").cell in
      Pilot.walk_to pilot (x - 1) y;
      Pilot.tap pilot Right
    in
    pull ();
    photo "levers-on" ~cells;
    pull ();
    pull ();
    let { x ; y } : Cell.t = (Pilot.position pilot "Inspector").cell in
    Pilot.walk_to pilot (x - 1) y;
    Pilot.tap pilot Right;
    Pilot.run pilot 10;
    photo "levers-inspector"
  );

  show_lesson "vault" (fun { pilot ; photo } ->
    let cells = (0, 0, 27, 7) in
    Pilot.walk_to pilot 8 3;
    photo "vault-closed" ~cells;
    for _ = 9 to 13 do Pilot.tap pilot Right; Pilot.tap pilot Right done;
    Pilot.walk_to pilot 14 2;
    for _ = 3 to 4 do Pilot.tap pilot Down; Pilot.tap pilot Down done;
    Pilot.walk_to pilot 21 2;
    Pilot.run pilot 5;
    photo "vault-open" ~cells
  );

  show_lesson "gossip" ~size:(1600, 800) (fun { pilot ; photo } ->
    Pilot.walk_to pilot 28 3;
    Pilot.run pilot 10;
    Pilot.tap pilot Space;
    photo "gossip"
  );

  show_lesson "minimap" ~size:(1600, 900) (fun { pilot ; photo } ->
    Pilot.tap pilot Space;
    photo "minimap"
  )

(* Chapter 11 *)

let photograph_cutscene () : unit =
  show ~size:(1600, 900) Big_board.BigBoard.bundles (Big_board.StarterBoard.create ()) (fun { pilot ; photo } ->
    Board.step pilot.board [ Pressed Right ];
    Pilot.wait_for pilot "the cutscene begins" (fun () -> Pilot.speaking pilot);
    Board.step pilot.board [ Released Right ];
    Pilot.run pilot 5;
    photo "cutscene-1";
    Pilot.tap pilot Space;
    photo "cutscene-2";
    Pilot.tap pilot Space;
    Pilot.wait_for pilot "the ruffian hides" (fun () -> Pilot.speaking pilot);
    Pilot.run pilot 5;
    photo "cutscene-3";
    Pilot.tap pilot Space;
    Pilot.run pilot 240;
    photo "cutscene-4"
  )

(* Part 4 *)

let map_camera : CameraAgent.camera_class =
  (** Displays the whole world at once *)
  let viewport : CameraAgent.viewport = { layer = WorldCamera.layer ; pos = Vec2.zero ; scale = 2. } in
  let displaying : unit CameraAgent.State.blueprint =
    { (CameraAgent.State.empty "Displaying") with view = (fun _ () -> [ viewport ]) }
  in
  { name = "Map" ; initial_state = (fun () -> CameraAgent.State.create displaying ()) }

let photograph_lantern () : unit =
  let blueprint = Lantern.World.create in
  let map_bundles = [
    { global_bundle with camera_classes = [ map_camera ] } ;
    { Lantern.Game.bundle with camera_classes = [] }
  ] in
  show map_bundles (blueprint ()) ~size:(1152, 672) (fun { photo ; _ } -> photo "lantern-map");

  let show_game : (show -> unit) -> unit = show ~size:(1600, 900) Lantern.Game.bundles (blueprint ()) in
  show_game (fun { pilot ; photo } ->
    Pilot.wait_for pilot "the introduction" (fun () -> Pilot.speaking pilot);
    Pilot.run pilot 5;
    photo "lantern-intro";
    Pilot.read_speech pilot;
    let { x ; y } : Cell.t = (Pilot.position pilot "Elder").cell in
    Pilot.walk_to pilot x (y + 1);
    Pilot.tap pilot Up;
    Pilot.run pilot 10;
    photo "lantern-elder";
    Pilot.read_speech pilot;

    (* Firefly number one, and then a visit to the goblin *)
    Walkthrough.catch pilot "Ember";
    Pilot.walk_to pilot 31 8;
    photo "lantern-following";
    Pilot.walk_to pilot 42 7;
    Pilot.tap pilot Right;
    Pilot.run pilot 10;
    photo "lantern-chase";
    Pilot.wait_for pilot "the goblin arrives" (fun () -> Pilot.state pilot "Goblin" = "Gloating");
    Pilot.run pilot 20;
    photo "lantern-caught"
  );

  show_game (fun { pilot ; photo } ->
    Pilot.read_speech pilot;
    List.iter (Walkthrough.deliver pilot) [ "Ember" ; "Flicker" ];
    Pilot.walk_to pilot 13 13;
    photo "lantern-shrine" ~cells:(2, 7, 22, 14);

    (* The grove *)
    Pilot.walk_to pilot 61 16;
    photo "lantern-boulder" ~cells:(38, 11, 71, 22);
    Walkthrough.open_grove pilot;
    Pilot.walk_to pilot 61 16;
    photo "lantern-gate" ~cells:(38, 11, 71, 22);

    (* The ending *)
    Walkthrough.catch pilot "Glimmer";
    Walkthrough.visit_shrine pilot;
    Pilot.wait_for pilot "the lantern is lit" (fun () -> Pilot.mentions pilot Lantern.Hud.layer "The lantern is lit!");
    Pilot.run pilot 130;
    photo "lantern-tour";
    Pilot.wait_for pilot "the elder speaks" (fun () -> Pilot.speaking pilot);
    Pilot.run pilot 5;
    photo "lantern-thanks";
    Pilot.tap pilot Space;
    photo "lantern-end"
  )

let photograph_cover () : unit =
  (** The village at the end of the game, without any text on top of it *)
  let bundles = [ global_bundle ; { Lantern.Game.bundle with camera_classes = [] } ] in
  show ~size:(1600, 900) bundles (Lantern.World.create ()) (fun { pilot ; photo } ->
    Walkthrough.win pilot;
    Pilot.wait_for pilot "the elder speaks" (fun () -> Pilot.speaking pilot);
    Pilot.read_speech pilot;
    Pilot.walk_to pilot 13 13;
    Pilot.run pilot 35;
    photo "lantern-cover"
  )

let () =
  match Sys.argv with
  | [| _ ; directory |] ->
    Photo.directory := if Filename.is_relative directory then Filename.concat (Sys.getcwd ()) directory else directory;
    (* The editor displays the name of the file being edited, so it should be a short one *)
    Sys.chdir (Filename.get_temp_dir_name ());
    Raylib.set_trace_log_level Raylib.TraceLogLevel.Warning;
    Raylib.set_config_flags [ Raylib.ConfigFlags.Window_hidden ];
    Raylib.init_window 1280 800 "Screenshots";
    photograph_hello ();
    photograph_editor ();
    photograph_lessons ();
    photograph_cutscene ();
    photograph_lantern ();
    photograph_cover ();
    Raylib.close_window ()
  | _ ->
    prerr_endline "usage: screenshots DIRECTORY";
    exit 2
