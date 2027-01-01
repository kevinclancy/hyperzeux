type any_mode =
  | Mode : (module Mode.S with type t = 'm) * 'm -> any_mode
  (** A mode along with its state *)

type t = {
  session : Session.t ;
  scenery : Scenery.t ;

  object_mode : ObjectMode.t ;
  agent_mode : AgentMode.t ;

  modes : (Raylib.Key.t * any_mode) list ;
  (** Every mode along with the key that switches to it, while holding control *)

  mutable mode : any_mode ;
  (** The current mode *)

  mutable panel : Raylib.Rectangle.t ;
  (** The area covered by the current mode's control panel *)

  mutable stroke_end : Cell.t option ;
  (** Where the mouse was on the last frame, if the user is dragging it across the board with the left button held *)

  mutable show_help : bool ;
}

type request =
  | Continue
  | Play of Blueprint.t

let create (assets : Assets.t) (catalog : Catalog.t) : t =
  let session = Session.create assets catalog in
  let object_mode = ObjectMode.create session in
  let agent_mode = AgentMode.create session in
  let objects = Mode ((module ObjectMode), object_mode) in
  let modes : (Raylib.Key.t * any_mode) list = [
    (One, objects) ;
    (Two, Mode ((module AgentMode), agent_mode)) ;
    (Three, Mode ((module RegionMode), RegionMode.create session)) ;
    (Four, Mode ((module AmbientMode), AmbientMode.create session)) ;
    (Five, Mode ((module TextMode), TextMode.create session)) ;
    (Six, Mode ((module LineMode), LineMode.create session)) ;
    (Seven, Mode ((module LayerMode), LayerMode.create session)) ;
    (Eight, Mode ((module WaypointMode), WaypointMode.create session)) ;
    (Nine, Mode ((module PathMode), PathMode.create session)) ;
  ] in
  let texture_name (object_name : string) : string =
    match Catalog.StaticObjects.find_opt catalog.static_objects object_name with
    | Some static_object -> static_object.editor_texture_name
    | None -> object_name
  in
  {
    session ;
    scenery = Scenery.create assets ~texture_name ;
    object_mode ;
    agent_mode ;
    modes ;
    mode = objects ;
    panel = Raylib.Rectangle.create 0. 0. 0. 0. ;
    stroke_end = None ;
    show_help = false
  }

let unload (editor : t) : unit =
  Scenery.unload editor.scenery

let open_file (editor : t) (filename : string) : (unit, string) result =
  Result.map (Session.set_blueprint editor.session filename) (BoardFile.load filename)

let explain (editor : t) (lines : string list) : unit =
  editor.session.dialog <- Some (Dialog.ask lines [ { label = "OK" ; image = None ; choose = Fun.id } ])

(* Commands *)

let confirm_discard (editor : t) (question : string) (proceed : unit -> unit) : unit =
  (** Calls [proceed], but asks [question] first if it would cause the user to lose their work *)
  if Session.is_modified editor.session then
    editor.session.dialog <- Some (Dialog.ask [ "You have unsaved changes." ; question ] [
      { label = "Discard changes" ; image = None ; choose = proceed } ;
      { label = "Cancel" ; image = None ; choose = Fun.id }
    ])
  else
    proceed ()

let confirm_quit (editor : t) (quit : unit -> unit) : unit =
  confirm_discard editor "Quit anyway?" quit

let ask_open (editor : t) : unit =
  confirm_discard editor "Open another board anyway?" (fun () ->
    editor.session.dialog <- Some (Dialog.prompt "File to open:" (open_file editor))
  )

let ask_save (editor : t) : unit =
  let { session ; _ } = editor in
  let submit (filename : string) : (unit, string) result =
    Result.map (fun () ->
      session.filename <- filename;
      session.saved <- BoardFile.encode session.blueprint;
      Session.notify session (Printf.sprintf "Saved to %s" filename)
    ) (BoardFile.save session.blueprint filename)
  in
  session.dialog <- Some (Dialog.prompt "Save the board to:" submit ~initial:session.filename)

let find_mode (editor : t) (key : Raylib.Key.t) : any_mode =
  List.assoc key editor.modes

let search_objects (editor : t) : unit =
  let find (text : string) : Dialog.choice list =
    List.map (fun (static_object : StaticObject.t) : Dialog.choice ->
      {
        label = static_object.name ;
        image = Some (static_object.editor_texture_name, Color.white) ;
        choose = (fun () ->
          ObjectMode.select editor.object_mode static_object;
          editor.mode <- find_mode editor One
        )
      }
    ) (Catalog.StaticObjects.search editor.session.catalog.static_objects text)
  in
  editor.session.dialog <- Some (Dialog.search "Choose a static object:" find)

let search_agents (editor : t) : unit =
  let find (text : string) : Dialog.choice list =
    List.map (fun (agent_class : Agent.agent_class) : Dialog.choice ->
      {
        label = agent_class.name ;
        image = Some (Sprite.texture_name agent_class.sprite South, agent_class.color) ;
        choose = (fun () ->
          AgentMode.select editor.agent_mode agent_class;
          editor.mode <- find_mode editor Two
        )
      }
    ) (Catalog.AgentClasses.search editor.session.catalog.agent_classes text)
  in
  editor.session.dialog <- Some (Dialog.search "Choose an agent class:" find)

let help = [
  "Alt-O", "open a board" ;
  "Alt-S", "save the board" ;
  "Ctrl-P", "play the board (Escape returns to the editor)" ;
  "", "" ;
  "Mouse wheel", "zoom" ;
  "Right button", "drag to pan" ;
  "", "" ;
  "Ctrl-1", "static objects" ;
  "Ctrl-2", "agents" ;
  "Ctrl-3", "regions" ;
  "Ctrl-4", "ambient agents" ;
  "Ctrl-5", "text" ;
  "Ctrl-6", "lines" ;
  "Ctrl-7", "layers" ;
  "Ctrl-8", "waypoints" ;
  "Ctrl-9", "paths" ;
  "", "" ;
  ", and .", "previous and next object or agent" ;
  "Ctrl-O", "search for a static object" ;
  "Ctrl-A", "search for an agent" ;
  "F", "fill an area with static objects" ;
  "Delete", "remove the hovered agent, in agent mode" ;
  "", "" ;
  "F1", "show or hide this list" ;
]
(** Each keyboard and mouse control along with what it does *)

let handle_shortcuts (editor : t) (input : Input.t) : request =
  (** Responds to the keys that work in every mode *)
  let { session ; _ } = editor in
  if input.pressed F1 then editor.show_help <- not editor.show_help;
  if input.alt && input.pressed O then ask_open editor
  else if input.alt && input.pressed S then ask_save editor
  else if input.control then begin
    if input.pressed O then search_objects editor
    else if input.pressed A then search_agents editor
    else Option.iter (fun (_, mode) -> editor.mode <- mode) (List.find_opt (fun (key, _) -> input.pressed key) editor.modes)
  end;
  if input.control && input.pressed P then Play session.blueprint else Continue

(* The mouse *)

let min_scale = 0.25
let max_scale = 8.

let move_view (editor : t) (input : Input.t) : unit =
  let { session ; panel ; _ } = editor in
  if input.right_down then session.view <- View.drag session.view input.mouse_movement;
  if input.wheel <> 0. && not (Rl.contains panel input.mouse) then
    let scale = session.view.scale *. Float.exp (0.1 *. input.wheel) in
    session.view <- View.zoom session.view ~around:input.mouse (Float.min max_scale (Float.max min_scale scale))

let locate (editor : t) (input : Input.t) : Mode.pointer =
  (** What the mouse is doing to the board *)
  let { session ; panel ; _ } = editor in
  let tiles = Session.tiles session in
  let cell = View.cell_at session.view input.mouse in
  let on_screen = Rl.contains (Raylib.Rectangle.create 0. 0. (Rl.screen_size ()).x (Rl.screen_size ()).y) input.mouse in
  let hovered =
    if on_screen && not (Rl.contains panel input.mouse) && TileGrid.contains tiles cell then Some cell else None
  in
  let stroke =
    match editor.stroke_end, hovered with
    | Some previous, _ when input.left_down -> Stroke.between previous cell
    | None, Some cell when input.left_pressed -> [ cell ]
    | _ -> []
  in
  editor.stroke_end <- if stroke = [] then None else Some cell;
  { hovered ; stroke = List.filter (TileGrid.contains tiles) stroke }

(* Drawing *)

let draw_board (editor : t) : unit =
  let { session ; scenery ; _ } = editor in
  let tiles = Session.tiles session in
  Raylib.clear_background (Raylib.Color.create 20 20 25 255);
  Scenery.draw scenery session.layer tiles session.view;
  Overlay.grid session.view tiles;
  Overlay.regions session;
  Overlay.paths session;
  Overlay.agents session;
  Overlay.waypoints session

let draw_status (editor : t) (pointer : Mode.pointer) (seconds : float) : unit =
  let open Raylib in
  let { session ; _ } = editor in
  let size = Gui.font_size in
  let bottom = get_screen_height () - 28 in
  draw_rectangle 0 (bottom - 6) (get_screen_width ()) 34 (color_alpha Color.black 0.8);
  let tiles = Session.tiles session in
  Option.iter (fun ({ x ; y } : Cell.t) ->
    draw_text (Printf.sprintf "(%d,%d)" x y) 10 bottom size Color.white;
    (* The distance from the opposite corner *)
    draw_text
      (Printf.sprintf "(%d,%d)" (TileGrid.width tiles - x - 1) (TileGrid.height tiles - y - 1))
      130 bottom size (color_alpha Color.white 0.6)
  ) pointer.hovered;
  let file = if session.filename = "" then "untitled" else session.filename in
  draw_text (Printf.sprintf "layer: %s    file: %s    F1: help" session.layer file) 260 bottom size Color.lightgray;
  begin match Assets.missing session.assets with
  | [] ->
    ()
  | name :: others ->
    let more = if others = [] then "" else Printf.sprintf " (and %d more)" (List.length others) in
    draw_text (Printf.sprintf "missing image: %s%s" name more) 10 (bottom - 36) size Color.orange
  end;
  session.notice <-
    Option.bind session.notice (fun (message, remaining) ->
      let width = measure_text message size in
      let left = (get_screen_width () - width) / 2 in
      draw_rectangle (left - 12) 10 (width + 24) 36 (color_alpha Color.black 0.9);
      draw_text message left 18 size Color.yellow;
      if remaining > seconds then Some (message, remaining -. seconds) else None
    )

let draw_help () : unit =
  let open Raylib in
  let line_height = 24 in
  let height = List.length help * line_height + 30 in
  draw_rectangle 10 10 680 height (color_alpha Color.black 0.92);
  draw_rectangle_lines 10 10 680 height Color.skyblue;
  List.iteri (fun i (control, effect_) ->
    let top = 25 + i * line_height in
    draw_text control 25 top Gui.font_size Color.skyblue;
    draw_text effect_ 190 top Gui.font_size Color.raywhite
  ) help

let run_dialog (editor : t) (dialog : Dialog.t) (input : Input.t) : unit =
  let { session ; _ } = editor in
  match Dialog.draw dialog session.assets input with
  | Unanswered ->
    ()
  | Dismissed ->
    session.dialog <- None
  | Answered act ->
    (* Acting on the answer may open another dialog, so close this one first *)
    session.dialog <- None;
    begin match act () with
    | Ok () ->
      ()
    | Error reason ->
      Dialog.complain dialog reason;
      session.dialog <- Some dialog
    end

let frame (editor : t) (input : Input.t) (seconds : float) : request =
  let { session ; _ } = editor in
  (* While a dialog is open, it gets all of the input *)
  let dialog = session.dialog in
  let board_input = if Option.is_none dialog then input else Input.nothing in
  let request = handle_shortcuts editor board_input in
  move_view editor board_input;
  let Mode ((module M), mode) = editor.mode in
  let pointer = locate editor board_input in
  if Option.is_none session.dialog then M.update mode session board_input pointer;

  draw_board editor;
  M.draw_overlay mode session pointer;
  if Option.is_some session.dialog then Raygui.lock ();
  editor.panel <- M.draw_panel mode session (if Option.is_none session.dialog then board_input else Input.nothing);
  Raygui.unlock ();
  draw_status editor pointer seconds;
  if editor.show_help then draw_help ();
  (* A dialog opened during this frame has to wait until the next one, or else it would receive the same input that opened it *)
  Option.iter (fun dialog -> run_dialog editor dialog input) dialog;
  request
