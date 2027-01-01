open Common

type t = {
  catalog : Catalog.t ;
  assets : Assets.t ;
  mutable blueprint : Blueprint.t ;
  mutable layer : string ;
  mutable view : View.t ;
  mutable filename : string ;
  mutable saved : string ;
  mutable dialog : Dialog.t option ;
  mutable notice : (string * float) option ;
}

let initial_view : View.t =
  { pos = Vec2.zero ; scale = 1. }

let default_layer = "main"

let empty_board () : Blueprint.t =
  let blueprint = Blueprint.create () in
  Blueprint.add_layer blueprint default_layer
    (TileGrid.create ~width:150 ~height:100 { object_name = Catalog.empty_object_name ; color = Color.white });
  blueprint

let set_blueprint (session : t) (filename : string) (blueprint : Blueprint.t) : unit =
  let layers = Blueprint.layers blueprint in
  session.blueprint <- blueprint;
  session.layer <- if StringMap.mem default_layer layers then default_layer else fst (StringMap.min_binding layers);
  session.view <- initial_view;
  session.filename <- filename;
  session.saved <- BoardFile.encode blueprint

let create (assets : Assets.t) (catalog : Catalog.t) : t =
  let blueprint = empty_board () in
  {
    catalog ;
    assets ;
    blueprint ;
    layer = default_layer ;
    view = initial_view ;
    filename = "" ;
    saved = BoardFile.encode blueprint ;
    dialog = None ;
    notice = None
  }

let is_modified (session : t) : bool =
  not (String.equal session.saved (BoardFile.encode session.blueprint))

let tiles (session : t) : TileGrid.t =
  Blueprint.layer session.blueprint session.layer

let select_layer (session : t) (layer : string) : unit =
  session.layer <- layer

let position (session : t) (cell : Cell.t) : Position.t =
  { layer = session.layer ; cell }

let notify (session : t) (message : string) : unit =
  session.notice <- Some (message, 6.)

let ask_name ?(initial : string option) (session : t) (question : string) ~(taken : string -> bool) (f : string -> unit) : unit =
  let submit (name : string) : (unit, string) result =
    let name = String.trim name in
    if String.equal name "" then Error "The name can't be blank"
    else if taken name then Error (Printf.sprintf "The name \"%s\" is already taken" name)
    else Ok (f name)
  in
  session.dialog <- Some (Dialog.prompt ?initial question submit)

let ask_size ?(initial : int option) (session : t) (question : string) (f : int -> unit) : unit =
  let submit (text : string) : (unit, string) result =
    match int_of_string_opt (String.trim text) with
    | Some n when 1 <= n && n <= Config.max_layer_size ->
      Ok (f n)
    | _ ->
      Error (Printf.sprintf "Enter a number between 1 and %d" Config.max_layer_size)
  in
  session.dialog <- Some (Dialog.prompt ?initial:(Option.map Int.to_string initial) question submit)
