(** Chapter 10: a camera that displays a small copy of the whole world *)

open Hyperzeux

let scale = 0.5

let viewport (board : BoardInterface.t) : CameraAgent.viewport =
  (** The whole world, in the top-right corner of the screen *)
  let margin = 20. in
  let screen = board.screen_size () in
  let world = board.layer_size WorldCamera.layer in
  (* The corner of the screen is this far to the left of the world, in pixels of the layer *)
  let x = world.x -. (screen.x -. margin) /. scale in
  { layer = WorldCamera.layer ; pos = { x ; y = -. margin /. scale } ; scale }

let minimap : CameraAgent.camera_class =
  let rec hidden : unit CameraAgent.State.blueprint = {
    (CameraAgent.State.empty "Hidden") with
      on_key_pressed = (fun _ () key ->
        if key = Space then Some (CameraAgent.State.create shown ()) else None
      )
  }

  and shown : unit CameraAgent.State.blueprint = {
    (CameraAgent.State.empty "Shown") with
      on_key_pressed = (fun _ () key ->
        if key = Space then Some (CameraAgent.State.create hidden ()) else None
      ) ;

      view = (fun board () -> [ viewport board ])
  } in
  { name = "Minimap" ; initial_state = (fun () -> CameraAgent.State.create hidden ()) }

let bundle : Bundle.t = {
  (Bundle.empty "minimap") with
    static_objects = Lantern.Scenery.static_objects ;
    camera_classes = [ minimap ]
}

let board () : Blueprint.t =
  (* The world of the game from part 4, inhabited only by an ordinary player *)
  let simplify (symbol : Sketch.symbol) : Sketch.symbol option =
    match symbol with
    | Scenery _ -> Some symbol
    | Agent (name, _) when String.equal name Player.agent_name -> Some Sketch.player
    | Agent _ | Waypoint _ | Region _ -> None
  in
  let legend = List.map (fun (c, symbols) -> (c, List.filter_map simplify symbols)) Lantern.World.legend in
  Sketch.board ~legend Lantern.World.picture
