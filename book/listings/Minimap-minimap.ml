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
