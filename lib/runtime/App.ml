type game = {
  board : Board.t ;
  renderer : BoardRenderer.t ;
  clock : Clock.t ;

  mutable keys : Key.event list ;
  (** The key events that haven't been delivered yet, in order *)
}

let start_game (assets : Assets.t) (catalog : Catalog.t) (blueprint : Blueprint.t) : (game, string list) result =
  Result.map
    (fun board -> { board ; renderer = BoardRenderer.create assets catalog board ; clock = Clock.create () ; keys = [] })
    (Board.create ~screen_size:(Rl.screen_size ()) catalog blueprint)

let stop_game (game : game) : unit =
  BoardRenderer.unload game.renderer;
  Board.stop game.board

let play_frame (game : game) (input : Input.t) (seconds : float) : unit =
  (** Advances the game by [seconds] seconds and draws it *)
  Board.set_screen_size game.board (Rl.screen_size ());
  game.keys <- game.keys @ input.game_keys;
  for _ = 1 to Clock.advance game.clock seconds do
    (* All of the key events go to the first tick *)
    let keys = game.keys in
    game.keys <- [];
    Board.step game.board keys
  done;
  Raylib.clear_background Raylib.Color.black;
  BoardRenderer.draw game.renderer

let with_window (title : string) ((width, height) : int * int) (f : unit -> unit) : unit =
  (** Calls [f] while a window is open *)
  Raylib.set_trace_log_level Raylib.TraceLogLevel.Warning;
  Raylib.set_config_flags Raylib.ConfigFlags.[ Window_resizable ; Vsync_hint ];
  Raylib.init_window width height title;
  (* Leave some room for the title bar and anything else on the edges of the monitor *)
  let monitor = Raylib.get_current_monitor () in
  let max_width = Raylib.get_monitor_width monitor - 20 in
  let max_height = Raylib.get_monitor_height monitor - 100 in
  if max_width > 0 && max_height > 0 && (width > max_width || height > max_height) then begin
    Raylib.set_window_size (min width max_width) (min height max_height);
    Raylib.set_window_position 10 50
  end;
  (* Escape is used for other things *)
  Raylib.set_exit_key Raylib.Key.Null;
  Raylib.set_target_fps Config.ticks_per_second;
  Fun.protect f ~finally:(fun () ->
    if Raylib.is_audio_device_ready () then Raylib.close_audio_device ();
    Raylib.close_window ()
  )

let with_drawing (f : unit -> 'a) : 'a =
  Raylib.begin_drawing ();
  Fun.protect f ~finally:Raylib.end_drawing

let default_size = (2048, 1120)

type screen =
  | Editing
  | Playing of game

let edit ?(title : string = "Hyperzeux")
         ?(size : int * int = default_size)
         ?(asset_directories : string list option)
         ?(board : string option)
         (bundles : Bundle.t list) : unit =
  let catalog = Catalog.of_bundles bundles in
  with_window title size (fun () ->
    let assets = Assets.create ?directories:asset_directories catalog.ascii_fonts in
    let editor = Editor.create assets catalog in
    Option.iter (fun filename ->
      match Editor.open_file editor filename with
      | Ok () -> ()
      | Error reason -> Editor.explain editor [ Printf.sprintf "%s can't be opened:" filename ; reason ]
    ) board;
    let screen = ref Editing in
    let quit = ref false in
    let edit_frame (input : Input.t) (seconds : float) : unit =
      match Editor.frame editor input seconds with
      | Continue ->
        ()
      | Play blueprint ->
        begin match start_game assets catalog blueprint with
        | Ok game -> screen := Playing game
        | Error problems -> Editor.explain editor ("This board can't be played:" :: problems)
        end
    in
    let protect (f : unit -> unit) : unit =
      (** Calls [f], which runs code belonging to the game. Mistakes in the game shouldn't bring down the editor. *)
      try f () with
      | e ->
        Editor.explain editor [ "The game stopped because of a problem:" ; Printexc.to_string e ];
        screen := Editing
    in
    let stop_playing (game : game) : unit =
      screen := Editing;
      protect (fun () -> stop_game game)
    in
    while not !quit do
      let input = Input.read () in
      let seconds = Raylib.get_frame_time () in
      (* Some operating systems only focus a window when the left button is pressed, but panning uses the right one *)
      if input.right_pressed && not (Raylib.is_window_focused ()) then Raylib.set_window_focused ();
      if Raylib.window_should_close () then begin
        begin match !screen with
        | Playing game -> stop_playing game
        | Editing -> ()
        end;
        Editor.confirm_quit editor (fun () -> quit := true)
      end;
      with_drawing (fun () ->
        match !screen with
        | Editing ->
          edit_frame input seconds
        | Playing game ->
          if input.pressed Escape then stop_playing game
          else
            protect (fun () ->
              try play_frame game input seconds with
              | e ->
                (* Scripts should still get a chance to clean up, but if that fails too, the original problem is
                   the one worth knowing about *)
                (try stop_game game with _ -> ());
                raise e
            )
      )
    done;
    Editor.unload editor;
    Assets.unload assets
  )

let play ?(title : string = "Hyperzeux")
         ?(size : int * int = default_size)
         ?(asset_directories : string list option)
         ~(board : string)
         (bundles : Bundle.t list) : unit =
  let catalog = Catalog.of_bundles bundles in
  let blueprint =
    match BoardFile.load board with
    | Ok blueprint -> blueprint
    | Error reason -> failwith (Printf.sprintf "%s can't be opened: %s" board reason)
  in
  with_window title size (fun () ->
    let assets = Assets.create ?directories:asset_directories catalog.ascii_fonts in
    match start_game assets catalog blueprint with
    | Error problems ->
      failwith (String.concat "\n" (Printf.sprintf "%s can't be played:" board :: problems))
    | Ok game ->
      Fun.protect ~finally:(fun () -> stop_game game; Assets.unload assets) (fun () ->
        while not (Raylib.window_should_close () || Raylib.is_key_pressed Raylib.Key.Escape) do
          let input = Input.read () in
          let seconds = Raylib.get_frame_time () in
          with_drawing (fun () -> play_frame game input seconds)
        done
      )
  )
