type t = {
  mutable static_object : StaticObject.t ;
  (** The kind of object being placed *)

  mutable color : Color.t ;
}

let title = "Static objects"

let create (session : Session.t) : t =
  let objects = session.catalog.static_objects in
  let first = Option.get (Catalog.StaticObjects.first objects) in
  (* The first object is normally the empty one, which isn't a very interesting thing to start with *)
  { static_object = Catalog.StaticObjects.next objects first ; color = Color.white }

let select (mode : t) (static_object : StaticObject.t) : unit =
  mode.static_object <- static_object

let draw_panel (mode : t) (session : Session.t) (_ : Input.t) : Raylib.Rectangle.t =
  Gui.panel ~width:300. ~height:400. title (fun panel ->
    let { static_object ; color } = mode in
    Gui.text panel static_object.name ~color:Raylib.Color.raywhite;
    Gui.text panel (Printf.sprintf "traversable: %b" static_object.traversable);
    Gui.preview panel session.assets static_object.editor_texture_name color;
    let objects = session.catalog.static_objects in
    Option.iter (fun move -> mode.static_object <- move objects static_object)
      (Gui.buttons panel [ ("<", Catalog.StaticObjects.prev) ; (">", Catalog.StaticObjects.next) ]);
    mode.color <- Gui.color panel color;
    Gui.text panel "Ctrl-O: search by name";
    Gui.text panel "F: fill the area"
  )

let tile (mode : t) : TileGrid.tile =
  { object_name = mode.static_object.name ; color = mode.color }

let update (mode : t) (session : Session.t) (input : Input.t) (pointer : Mode.pointer) : unit =
  let tiles = Session.tiles session in
  let objects = session.catalog.static_objects in
  if input.pressed Comma then mode.static_object <- Catalog.StaticObjects.prev objects mode.static_object;
  if input.pressed Period then mode.static_object <- Catalog.StaticObjects.next objects mode.static_object;
  List.iter (fun cell -> TileGrid.set tiles cell (tile mode)) pointer.stroke;
  Option.iter (fun cell ->
    if input.pressed F && not input.control then
      List.iter (fun cell -> TileGrid.set tiles cell (tile mode)) (FloodFill.area tiles cell)
  ) pointer.hovered

let draw_overlay (_ : t) (session : Session.t) (pointer : Mode.pointer) : unit =
  Option.iter (fun cell -> Overlay.outline session.view cell Raylib.Color.white) pointer.hovered
