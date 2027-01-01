let layer = "main"

type data = {
  mutable target : Vec2.t ;
  (** The point that the camera is aimed at, in pixels relative to the layer's top-left corner *)

  mutable scale : float ;
  (** How many times larger than its actual size everything is displayed *)
}

let channel : data CameraAcquisition.channel = CameraAcquisition.create "world_camera"

let look_at (data : data) (point : Vec2.t) : unit =
  data.target <- point

let set_scale (data : data) (scale : float) : unit =
  data.scale <- scale

let axis_offset (target : float) (view_length : float) (layer_length : float) : float =
  (** The edge of the part of the layer to display, along one axis.

      ## Parameters

      * [target] - The coordinate that the camera is aimed at

      * [view_length] - The length of the part of the layer that fits on the screen

      * [layer_length] - The length of the whole layer *)
  if layer_length <= view_length then
    (* The whole layer fits, so center it *)
    (layer_length -. view_length) /. 2.
  else
    Float.min (Float.max (target -. view_length /. 2.) 0.) (layer_length -. view_length)

let viewport (board : BoardInterface.t) (target : Vec2.t) (scale : float) : CameraAgent.viewport list =
  let view_size = Vec2.scale (1. /. scale) (board.screen_size ()) in
  let layer_size = board.layer_size layer in
  [
    {
      layer ;
      pos = {
        x = axis_offset target.x view_size.x layer_size.x ;
        y = axis_offset target.y view_size.y layer_size.y
      } ;
      scale
    }
  ]

let player_center (board : BoardInterface.t) : Vec2.t option =
  (** The center of the player, if there is one *)
  Option.map
    (fun player -> Cell.center (PuppetExternal.get_pos player).cell)
    (board.find_puppet Player.agent_name)

let rec following_player : data CameraAgent.State.blueprint = {
  (CameraAgent.State.empty "FollowingPlayer") with
    script = (fun board data ->
      while true do
        Option.iter (look_at data) (player_center board);
        Script.wait 1
      done
    ) ;

    handlers = (fun data -> [
      CameraAcquisition.handler channel data
        ~view:(fun board data -> viewport board data.target data.scale)
        ~return_state:(fun data -> CameraAgent.State.create following_player data)
    ]) ;

    (* Rather than using [target], which is where the player was on the last tick, look at where they are right now.
       Otherwise the whole world would jitter whenever they take a step. *)
    view = (fun board data ->
      viewport board (Option.value (player_center board) ~default:data.target) data.scale
    )
}

let pan_along_path ?(before : Cell.t option)
                   ?(after : Cell.t option)
                   ~(speed : float)
                   (path_name : string)
                   (board : BoardInterface.t)
                   (data : data) : unit =
  let path = board.get_named_path path_name in
  let cells = Option.to_list before @ path.nodes @ Option.to_list after in
  Option.iter (fun curve ->
    let duration = Config.ticks_of_seconds (Curve.length curve /. speed) in
    for tick = 1 to duration do
      look_at data (Curve.at curve (speed *. Float.of_int tick *. Config.seconds_per_tick));
      Script.wait 1
    done
  ) (Curve.through (List.map Cell.center cells))

let camera_class : CameraAgent.camera_class = {
  name = "WorldCamera" ;
  initial_state = (fun () -> CameraAgent.State.create following_player { target = Vec2.zero ; scale = 4. })
}
