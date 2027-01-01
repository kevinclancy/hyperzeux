(** Writes text directly onto the board *)

type state =
  | Locating
  (** Waiting for the user to choose where to write *)
  | Writing of { left : int ; cursor : Cell.t }
  (** The next character goes at [cursor]. New lines start at column [left]. *)

type t = {
  mutable state : state ;
  mutable color : Color.t ;
}

let title = "Text"

let create (_ : Session.t) : t =
  { state = Locating ; color = Color.white }

let draw_panel (mode : t) (_ : Session.t) (_ : Input.t) : Raylib.Rectangle.t =
  Gui.panel ~width:350. ~height:260. title (fun panel ->
    begin match mode.state with
    | Locating ->
      Gui.text panel "Click a cell to begin writing."
    | Writing _ ->
      Gui.text panel "Type text.";
      Gui.text panel "Press Escape when finished."
    end;
    mode.color <- Gui.color panel mode.color
  )

let write (mode : t) (tiles : TileGrid.t) (left : int) (cursor : Cell.t) (c : char) : unit =
  TileGrid.set tiles cursor { object_name = AsciiFont.object_for_char c ; color = mode.color };
  mode.state <- if cursor.x + 1 < TileGrid.width tiles then Writing { left ; cursor = Cell.step cursor East } else Locating

let erase (mode : t) (tiles : TileGrid.t) (left : int) (cursor : Cell.t) : unit =
  (** Move the cursor back and erase whatever is there *)
  if cursor.x > left then begin
    let cursor = Cell.step cursor West in
    TileGrid.set tiles cursor { object_name = Catalog.empty_object_name ; color = Color.white };
    mode.state <- Writing { left ; cursor }
  end

let start_line (mode : t) (tiles : TileGrid.t) (left : int) (row : int) : unit =
  mode.state <- if row < TileGrid.height tiles then Writing { left ; cursor = { x = left ; y = row } } else Locating

let update (mode : t) (session : Session.t) (input : Input.t) (pointer : Mode.pointer) : unit =
  let tiles = Session.tiles session in
  String.iter (fun c ->
    match mode.state with
    | Writing { left ; cursor } when TileGrid.contains tiles cursor -> write mode tiles left cursor c
    | _ -> ()
  ) input.typed;
  begin match mode.state with
  | Writing { left ; cursor } when not (TileGrid.contains tiles cursor) ->
    (* The user has switched to a smaller layer *)
    ignore left;
    mode.state <- Locating
  | Writing { left ; cursor } ->
    if input.pressed Escape then mode.state <- Locating
    else if input.pressed Backspace then erase mode tiles left cursor
    else if input.pressed Enter then start_line mode tiles left (cursor.y + 1)
  | Locating ->
    ()
  end;
  Option.iter (fun (cell : Cell.t) -> mode.state <- Writing { left = cell.x ; cursor = cell }) (Mode.clicked input pointer)

let draw_overlay (mode : t) (session : Session.t) (pointer : Mode.pointer) : unit =
  match mode.state with
  | Writing { cursor ; _ } ->
    Overlay.outline session.view cursor Raylib.Color.yellow
  | Locating ->
    Option.iter (fun cell -> Overlay.outline session.view cell Raylib.Color.white) pointer.hovered
