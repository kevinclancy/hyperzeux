open Hyperzeux
open Common

type symbol =
  | Scenery of string * Color.t
  | Agent of string * Agent.agent_class
  | Waypoint of string
  | Region of string

let player : symbol =
  Agent (Player.agent_name, Player.agent_class)

let tile (object_name : string) : symbol =
  Scenery (object_name, Color.white)

let include_cell (region : Region.t) ({ x ; y } : Cell.t) : Region.t =
  (** Stretches the only component of [region] so that it includes the given cell *)
  let component : Region.component =
    match StringMap.find_opt "0" region.components with
    | Some c ->
      { c with left = min c.left x ; right = max c.right x ; top = min c.top y ; bottom = max c.bottom y }
    | None ->
      { layer = WorldCamera.layer ; left = x ; right = x ; top = y ; bottom = y }
  in
  { region with components = StringMap.singleton "0" component }

let add_symbol (bp : Blueprint.t) (cell : Cell.t) (symbol : symbol) : unit =
  let position : Position.t = { layer = WorldCamera.layer ; cell } in
  match symbol with
  | Scenery (object_name, color) ->
    TileGrid.set (Blueprint.layer bp WorldCamera.layer) cell { object_name ; color }
  | Agent (name, { name = agent_class ; color ; _ }) ->
    Blueprint.add_agent bp { name ; agent_class ; color ; position ; speed = None }
  | Waypoint name ->
    Blueprint.add_waypoint bp { name ; position ; description = "" }
  | Region name ->
    let region = StringMap.find_opt name (Blueprint.regions bp) in
    let region = Option.value region ~default:Region.empty in
    Blueprint.add_region bp name (include_cell region cell)

let board ~(legend : (char * symbol list) list) (rows : string list) : Blueprint.t =
  let width = match rows with [] -> invalid_arg "Sketch.board: no rows" | row :: _ -> String.length row in
  List.iteri (fun y row ->
    if String.length row <> width then
      invalid_arg (Printf.sprintf "Sketch.board: row %d has %d cells rather than %d" y (String.length row) width)
  ) rows;
  let bp = GlobalBundle.starter_board () in
  Blueprint.remove_agent bp Player.agent_name;
  Blueprint.resize_layer bp WorldCamera.layer ~width ~height:(List.length rows)
    { object_name = Catalog.empty_object_name ; color = Color.white };
  List.iteri (fun y row ->
    String.iteri (fun x c ->
      List.iter (add_symbol bp { x ; y }) (Option.value (List.assoc_opt c legend) ~default:[])
    ) row
  ) rows;
  bp
