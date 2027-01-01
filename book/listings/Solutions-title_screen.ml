let title_screen : CameraAgent.camera_class =
  let gone : unit CameraAgent.State.blueprint = CameraAgent.State.empty "Gone" in
  let showing : unit CameraAgent.State.blueprint = {
    (CameraAgent.State.empty "Showing") with
      view = (fun _ () -> [ { layer = "title" ; pos = Vec2.zero ; scale = 4. } ]) ;

      on_key_pressed = (fun _ () key ->
        if key = Space then Some (CameraAgent.State.create gone ()) else None
      )
  } in
  { name = "TitleScreen" ; initial_state = (fun () -> CameraAgent.State.create showing ()) }
