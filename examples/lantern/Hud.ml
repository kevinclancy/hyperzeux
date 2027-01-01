(** Displays the player's progress at the top of the screen *)

open Hyperzeux

let layer = "hud"
let text_region = "hud text"

let width = 21
(** The width of the display, in cells *)

let show (board : BoardInterface.t) (line : string) : unit =
  (** Replaces the text being displayed *)
  board.draw_text text_region ~fill:"empty" Color.yellow [ " " ^ line ]

let margin : Vec2.t = { x = 2. ; y = 2. }
(** The distance between the display and the corner of the screen, in pixels of the layer *)

let camera_class : CameraAgent.camera_class =
  let displaying : unit CameraAgent.State.blueprint = {
    (CameraAgent.State.empty "Displaying") with
      view = (fun _ () -> [ { layer ; pos = Vec2.scale (-1.) margin ; scale = 3. } ])
  } in
  { name = "Hud" ; initial_state = (fun () -> CameraAgent.State.create displaying ()) }

let add_to (bp : Blueprint.t) : unit =
  (** Adds everything that this module needs to a board *)
  Blueprint.add_layer bp layer
    (TileGrid.create ~width ~height:1 { object_name = "empty" ; color = Color.white });
  Blueprint.add_region bp text_region {
    description = "Where the player's progress is displayed" ;
    components = Common.StringMap.singleton "0"
      ({ layer ; left = 0 ; top = 0 ; right = width - 1 ; bottom = 0 } : Region.component)
  }
