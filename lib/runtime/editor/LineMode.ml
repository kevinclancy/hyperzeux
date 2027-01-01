(** Draws lines, such as the walls of a building *)

type t = {
  list_state : Gui.list_state ;

  mutable style : LineStyle.t option ;
  (** The selected line style. None if the game doesn't define any. *)

  mutable color : Color.t ;
}

let title = "Lines"

let create (session : Session.t) : t =
  { list_state = Gui.create_list () ; style = Catalog.LineStyles.first session.catalog.line_styles ; color = Color.white }

let draw_panel (mode : t) (session : Session.t) (_ : Input.t) : Raylib.Rectangle.t =
  Gui.panel ~width:350. ~height:560. title (fun panel ->
    let styles = session.catalog.line_styles in
    let names = List.map LineStyle.name (Catalog.LineStyles.to_list styles) in
    let selected = Gui.choose mode.list_state (Gui.row panel 360.) names (Option.map LineStyle.name mode.style) in
    (* Clicking on the selected style would deselect it, which isn't useful *)
    Option.iter (fun name -> mode.style <- Catalog.LineStyles.find_opt styles name) selected;
    mode.color <- Gui.color panel mode.color
  )

let update (mode : t) (session : Session.t) (_ : Input.t) (pointer : Mode.pointer) : unit =
  Option.iter (fun style ->
    List.iter (fun cell -> LineStyle.draw style (Session.tiles session) cell mode.color) pointer.stroke
  ) mode.style

let draw_overlay (_ : t) (session : Session.t) (pointer : Mode.pointer) : unit =
  Option.iter (fun cell -> Overlay.outline session.view cell Raylib.Color.white) pointer.hovered
