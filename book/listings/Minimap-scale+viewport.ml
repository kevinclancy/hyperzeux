let scale = 0.5

let viewport (board : BoardInterface.t) : CameraAgent.viewport =
  (** The whole world, in the top-right corner of the screen *)
  let margin = 20. in
  let screen = board.screen_size () in
  let world = board.layer_size WorldCamera.layer in
  (* The corner of the screen is this far to the left of the world, in pixels of the layer *)
  let x = world.x -. (screen.x -. margin) /. scale in
  { layer = WorldCamera.layer ; pos = { x ; y = -. margin /. scale } ; scale }
