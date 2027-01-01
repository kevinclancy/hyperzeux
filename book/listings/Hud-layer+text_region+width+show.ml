let layer = "hud"

let text_region = "hud text"

let width = 21
(** The width of the display, in cells *)

let show (board : BoardInterface.t) (line : string) : unit =
  (** Replaces the text being displayed *)
  board.draw_text text_region ~fill:"empty" Color.yellow [ " " ^ line ]
