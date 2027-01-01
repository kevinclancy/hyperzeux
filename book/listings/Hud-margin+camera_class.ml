let margin : Vec2.t = { x = 2. ; y = 2. }
(** The distance between the display and the corner of the screen, in pixels of the layer *)

let camera_class : CameraAgent.camera_class =
  let displaying : unit CameraAgent.State.blueprint = {
    (CameraAgent.State.empty "Displaying") with
      view = (fun _ () -> [ { layer ; pos = Vec2.scale (-1.) margin ; scale = 3. } ])
  } in
  { name = "Hud" ; initial_state = (fun () -> CameraAgent.State.create displaying ()) }
