(** What the editor's modes have in common. Each mode edits one aspect of the board. *)

type pointer = {
  hovered : Cell.t option ;
  (** The cell of the current layer that the mouse is over. None if the mouse is off of the layer or
      over a control panel, or if the user has to respond to a dialog. *)

  stroke : Cell.t list ;
  (** The cells that the mouse has passed over since the last frame while the left button was held, in order *)
}

module type S = sig
  type t
  (** The state of the mode, which persists while the user is in other modes *)

  val create : Session.t -> t

  val title : string
  (** The title of the mode's control panel *)

  val draw_panel : t -> Session.t -> Input.t -> Raylib.Rectangle.t
  (** Draws the mode's control panel and responds to the user's interactions with it. Returns the area that it covers. *)

  val update : t -> Session.t -> Input.t -> pointer -> unit
  (** Responds to the user's interactions with the board itself *)

  val draw_overlay : t -> Session.t -> pointer -> unit
  (** Draws anything that should appear on top of the board *)
end

let clicked (input : Input.t) (pointer : pointer) : Cell.t option =
  (** The cell that the user has just clicked, if any *)
  if input.left_pressed then pointer.hovered else None
