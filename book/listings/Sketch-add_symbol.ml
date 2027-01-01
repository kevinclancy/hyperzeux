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
