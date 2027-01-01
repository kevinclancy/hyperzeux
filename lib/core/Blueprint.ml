open Common

type agent = {
  name : string ;
  agent_class : string ;
  color : Color.t ;
  position : Position.t ;
  speed : float option ;
}

type ambient_agent = {
  name : string ;
  agent_class : string ;
}

type waypoint = {
  name : string ;
  position : Position.t ;
  description : string ;
}

type t = {
  mutable layers : TileGrid.t StringMap.t ;
  mutable agents : agent StringMap.t ;
  mutable ambient_agents : ambient_agent StringMap.t ;
  mutable waypoints : waypoint StringMap.t ;
  mutable regions : Region.t StringMap.t ;
  mutable paths : Path.t StringMap.t ;
}

let create () : t =
  {
    layers = StringMap.empty ;
    agents = StringMap.empty ;
    ambient_agents = StringMap.empty ;
    waypoints = StringMap.empty ;
    regions = StringMap.empty ;
    paths = StringMap.empty ;
  }

let layers (bp : t) : TileGrid.t StringMap.t =
  bp.layers

let layer (bp : t) (name : string) : TileGrid.t =
  StringMap.find name bp.layers

let contains_pos (bp : t) (pos : Position.t) : bool =
  match StringMap.find_opt pos.layer bp.layers with
  | Some tiles ->
    TileGrid.contains tiles pos.cell
  | None ->
    false

let add_layer (bp : t) (name : string) (tiles : TileGrid.t) : unit =
  assert (not (StringMap.mem name bp.layers));
  bp.layers <- StringMap.add name tiles bp.layers

let crop_region (bp : t) (region : Region.t) : Region.t =
  (** The part of [region] which is inside of a layer *)
  let crop_component (_ : string) (c : Region.component) : Region.component option =
    Option.bind (StringMap.find_opt c.layer bp.layers) (fun tiles ->
      let left = max c.left 0 in
      let top = max c.top 0 in
      let right = min c.right (TileGrid.width tiles - 1) in
      let bottom = min c.bottom (TileGrid.height tiles - 1) in
      if left <= right && top <= bottom then Some { c with left ; top ; right ; bottom } else None
    )
  in
  { region with components = StringMap.filter_map crop_component region.components }

let crop_to_layers (bp : t) : unit =
  (** Remove everything that isn't inside of a layer anymore *)
  bp.agents <- StringMap.filter (fun _ (agent : agent) -> contains_pos bp agent.position) bp.agents;
  bp.waypoints <- StringMap.filter (fun _ (waypoint : waypoint) -> contains_pos bp waypoint.position) bp.waypoints;
  bp.regions <- StringMap.map (crop_region bp) bp.regions

let remove_layer (bp : t) (name : string) : unit =
  bp.layers <- StringMap.remove name bp.layers;
  crop_to_layers bp

let resize_layer (bp : t) (name : string) ~(width : int) ~(height : int) (tile : TileGrid.tile) : unit =
  let tiles = TileGrid.resize (layer bp name) ~width ~height tile in
  bp.layers <- StringMap.add name tiles bp.layers;
  crop_to_layers bp

let agents (bp : t) : agent StringMap.t =
  bp.agents

let agent_at (bp : t) (pos : Position.t) : agent option =
  Option.map snd (StringMap.min_binding_opt
    (StringMap.filter (fun _ (agent : agent) -> agent.position = pos) bp.agents))

let add_agent (bp : t) (agent : agent) : unit =
  let others = StringMap.filter (fun _ (other : agent) -> other.position <> agent.position) bp.agents in
  bp.agents <- StringMap.add agent.name agent others

let remove_agent (bp : t) (name : string) : unit =
  bp.agents <- StringMap.remove name bp.agents

let ambient_agents (bp : t) : ambient_agent StringMap.t =
  bp.ambient_agents

let add_ambient_agent (bp : t) (agent : ambient_agent) : unit =
  bp.ambient_agents <- StringMap.add agent.name agent bp.ambient_agents

let remove_ambient_agent (bp : t) (name : string) : unit =
  bp.ambient_agents <- StringMap.remove name bp.ambient_agents

let waypoints (bp : t) : waypoint StringMap.t =
  bp.waypoints

let waypoint_at (bp : t) (pos : Position.t) : waypoint option =
  Option.map snd (StringMap.min_binding_opt
    (StringMap.filter (fun _ (waypoint : waypoint) -> waypoint.position = pos) bp.waypoints))

let add_waypoint (bp : t) (waypoint : waypoint) : unit =
  let others = StringMap.filter (fun _ (other : waypoint) -> other.position <> waypoint.position) bp.waypoints in
  bp.waypoints <- StringMap.add waypoint.name waypoint others

let remove_waypoint (bp : t) (name : string) : unit =
  bp.waypoints <- StringMap.remove name bp.waypoints

let regions (bp : t) : Region.t StringMap.t =
  bp.regions

let add_region (bp : t) (name : string) (region : Region.t) : unit =
  bp.regions <- StringMap.add name (crop_region bp region) bp.regions

let remove_region (bp : t) (name : string) : unit =
  bp.regions <- StringMap.remove name bp.regions

let paths (bp : t) : Path.t StringMap.t =
  bp.paths

let add_path (bp : t) (name : string) (path : Path.t) : unit =
  bp.paths <- StringMap.add name path bp.paths

let remove_path (bp : t) (name : string) : unit =
  bp.paths <- StringMap.remove name bp.paths
