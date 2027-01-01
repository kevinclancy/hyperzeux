(** Selects, creates, deletes, and resizes layers *)

open Common

type t = {
  list_state : Gui.list_state ;
}

let title = "Layers"

let create (_ : Session.t) : t =
  { list_state = Gui.create_list () }

let blank : TileGrid.tile =
  (** What new cells contain *)
  { object_name = Catalog.empty_object_name ; color = Color.white }

let add_layer (session : Session.t) : unit =
  let taken (name : string) : bool = StringMap.mem name (Blueprint.layers session.blueprint) in
  Session.ask_name session "Name of the new layer:" ~taken (fun name ->
    Session.ask_size session "Width of the new layer, in cells:" (fun width ->
      Session.ask_size session "Height of the new layer, in cells:" (fun height ->
        Blueprint.add_layer session.blueprint name (TileGrid.create ~width ~height blank);
        Session.select_layer session name
      )
    )
  )

let delete_layer (session : Session.t) : unit =
  let layers = Blueprint.layers session.blueprint in
  if StringMap.cardinal layers = 1 then Session.notify session "A board must have at least one layer"
  else
    let doomed = session.layer in
    let delete () : unit =
      let survivor, _ = StringMap.min_binding (StringMap.remove doomed layers) in
      Session.select_layer session survivor;
      Blueprint.remove_layer session.blueprint doomed
    in
    session.dialog <- Some (Dialog.ask
      [ Printf.sprintf "Delete the layer \"%s\", along with everything on it?" doomed ]
      [ { label = "Delete" ; image = None ; choose = delete } ; { label = "Cancel" ; image = None ; choose = Fun.id } ])

let resize_layer (session : Session.t) : unit =
  let name = session.layer in
  let tiles = Session.tiles session in
  Session.ask_size session "New width, in cells:" ~initial:(TileGrid.width tiles) (fun width ->
    Session.ask_size session "New height, in cells:" ~initial:(TileGrid.height tiles) (fun height ->
      Blueprint.resize_layer session.blueprint name ~width ~height blank
    )
  )

let draw_panel (mode : t) (session : Session.t) (_ : Input.t) : Raylib.Rectangle.t =
  Gui.panel ~width:350. ~height:600. title (fun panel ->
    let names = List.map fst (StringMap.to_list (Blueprint.layers session.blueprint)) in
    Option.iter (Session.select_layer session)
      (Gui.choose mode.list_state (Gui.row panel 450.) names (Some session.layer));
    let tiles = Session.tiles session in
    Gui.text panel (Printf.sprintf "%d by %d cells" (TileGrid.width tiles) (TileGrid.height tiles));
    match Gui.buttons panel [ ("New", add_layer) ; ("Delete", delete_layer) ; ("Resize", resize_layer) ] with
    | Some action -> action session
    | None -> ()
  )

let update (_ : t) (_ : Session.t) (_ : Input.t) (_ : Mode.pointer) : unit = ()
let draw_overlay (_ : t) (_ : Session.t) (_ : Mode.pointer) : unit = ()
