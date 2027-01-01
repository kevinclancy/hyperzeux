(** A camera which displays the speech box controlled by [Speech] *)

let layer = "speech_box"
let text_region = "speech_box"
let name_region = "speech_name_tag"

let viewport (board : BoardInterface.t) : CameraAgent.viewport =
  (** Displays the speech layer in the center of the screen, as large as it can be without blurring or cutting off the text *)
  let screen = board.screen_size () in
  let size = board.layer_size layer in
  let scale = Float.max 1. (Float.floor (Float.min (screen.x /. size.x) (screen.y /. size.y))) in
  { layer ; scale ; pos = Vec2.scale 0.5 (Vec2.sub size (Vec2.scale (1. /. scale) screen)) }

type speech_state =
  | Visible of unit Reply.t
  (** [Visible acknowledged] means that the speech box is being displayed. [acknowledged] is
      fulfilled when the user indicates that they have finished reading it. *)
  | Hidden
  (** The speech box is not being displayed *)

type data = {
  mutable speech_state : speech_state
}

let speaking : data CameraAgent.State.blueprint = {
  (CameraAgent.State.empty "Speech") with
    handlers = (fun data -> [
      CameraAgent.State.on Speech.channel (fun board command ->
        begin match command with
        | Display { lines ; speaker ; acknowledged } ->
          let name = Option.fold ~none:"" ~some:PuppetExternal.get_name speaker in
          let color = Option.fold ~none:Color.white ~some:PuppetExternal.get_color speaker in
          board.draw_text text_region ~fill:"empty" color lines;
          board.draw_text name_region ~fill:"double_line_xexw" color [ name ];
          data.speech_state <- Visible acknowledged
        | Close ->
          data.speech_state <- Hidden
        end;
        None
      )
    ]) ;

    on_key_pressed = (fun board data key ->
      begin match key, data.speech_state with
      | Space, Visible acknowledged ->
        board.fulfil acknowledged ()
      | _ ->
        ()
      end;
      None
    ) ;

    view = (fun board data ->
      match data.speech_state with
      | Visible _ ->
        [ viewport board ]
      | Hidden ->
        []
    )
}

let camera_class : CameraAgent.camera_class = {
  name = "SpeechCamera" ;
  initial_state = (fun () -> CameraAgent.State.create speaking { speech_state = Hidden })
}
