open Common

type layer = {
  tiles : TileGrid.t ;
  (** The scenery of this layer *)

  solid : bool array ;
  (** Whether the scenery at each cell keeps agents out. Arranged row by row. *)

  occupants : agent option array ;
  (** The agent at each cell. Arranged row by row. *)
}

and agent = {
  puppet : Puppet.t ;
  (** The physical body that this agent controls *)

  controls : Puppet.controls ;
  (** The environment's powers over [puppet] *)

  runner : Agent.State.Runner.t ;
  (** The brain that controls [puppet] *)

  speed : float ;
  (** The agent's speed, in multiples of [Config.speed] *)

  mutable action_meter : float ;
  (** How much of the time required for its next action has passed. The agent can act once this reaches 1. *)

  mutable last_result : Action.result ;
  (** The outcome of the last action that the agent submitted *)

  mutable events : Agent.event list ;
  (** What has happened to the agent since it was last informed, most recent first *)
}

type region_agent = {
  region : Region.t ;
  (** The region that the agent watches over *)

  region_runner : RegionAgent.State.Runner.t ;

  mutable region_events : RegionAgent.event list ;
  (** What has happened in the region since the agent was last informed, most recent first *)
}

type t = {
  rng : Random.State.t ;
  post : PostOffice.t ;
  static_objects : Catalog.StaticObjects.t ;
  layers : layer StringMap.t ;
  mutable screen_size : Vec2.t ;

  mutable agents : agent StringMap.t ;
  (** Maps the name of each agent to the agent *)

  mutable ambient_agents : AmbientAgent.State.Runner.t list ;
  mutable region_agents : region_agent list ;

  mutable cameras : CameraAgent.State.Runner.t list ;
  (** All cameras, in drawing order *)

  mutable pending_edits : (unit -> unit) list ;
  (** Modifications to the scenery to perform at the end of this tick, most recent first *)
}

(* Accessing the layers *)

let index (layer : layer) (cell : Cell.t) : int =
  cell.y * TileGrid.width layer.tiles + cell.x

let is_open (board : t) (pos : Position.t) : bool =
  (** Is [pos] on the board and free of solid scenery? *)
  match StringMap.find_opt pos.layer board.layers with
  | Some layer ->
    TileGrid.contains layer.tiles pos.cell && not layer.solid.(index layer pos.cell)
  | None ->
    false

let occupant (board : t) (pos : Position.t) : agent option =
  (** The agent at [pos].
      Precondition: [pos] is on the board *)
  let layer = StringMap.find pos.layer board.layers in
  layer.occupants.(index layer pos.cell)

let set_occupant (board : t) (pos : Position.t) (agent : agent option) : unit =
  let layer = StringMap.find pos.layer board.layers in
  layer.occupants.(index layer pos.cell) <- agent

let set_static_object (board : t) (pos : Position.t) (tile : TileGrid.tile) : unit =
  let layer = StringMap.find pos.layer board.layers in
  match Catalog.StaticObjects.find_opt board.static_objects tile.object_name with
  | Some static_object ->
    TileGrid.set layer.tiles pos.cell tile;
    layer.solid.(index layer pos.cell) <- not static_object.traversable
  | None ->
    invalid_arg (Printf.sprintf "there is no static object named \"%s\"" tile.object_name)

let layer_names (board : t) : string list =
  List.map fst (StringMap.to_list board.layers)

let tiles (board : t) (layer_name : string) : TileGrid.t =
  (StringMap.find layer_name board.layers).tiles

(* Creating a board *)

let find (kind : string) (things : 'a StringMap.t) (name : string) : 'a =
  (** [find kind things name] finds the thing named [name], where [kind] describes what sort of thing we're looking for *)
  match StringMap.find_opt name things with
  | Some thing ->
    thing
  | None ->
    raise (BoardInterface.Not_on_board (Printf.sprintf "%s named \"%s\"" kind name))

let find_path (board : t) (start : Position.t) (goal : Position.t) : Direction.t list option =
  if not (String.equal start.layer goal.layer) then
    None
  else
    let layer = find "layer" board.layers start.layer in
    Pathfinder.find
      ~width:(TileGrid.width layer.tiles)
      ~height:(TileGrid.height layer.tiles)
      ~walkable:(fun cell ->
        let i = index layer cell in
        not layer.solid.(i) && Option.is_none layer.occupants.(i)
      )
      start.cell
      goal.cell

let draw_text (board : t) (region : Region.t) (fill : string) (color : Color.t) (lines : string list) : unit =
  (** Write [lines] into the sole component of [region], filling the rest of it with [fill] *)
  let _, component = StringMap.choose region.components in
  let lines = Array.of_list lines in
  for y = component.top to component.bottom do
    let row = y - component.top in
    let line = if row < Array.length lines then lines.(row) else "" in
    for x = component.left to component.right do
      let column = x - component.left in
      let tile : TileGrid.tile =
        if column < String.length line then
          { object_name = AsciiFont.object_for_char line.[column] ; color }
        else
          { object_name = fill ; color = Color.white }
      in
      set_static_object board (Position.make component.layer x y) tile
    done
  done

let interface (board : t) (blueprint : Blueprint.t) (sender : int) : BoardInterface.t =
  (** The interface used by the agent identified by [sender] *)
  (* The game shouldn't be affected if somebody edits the blueprint later on, so we look up everything we need now *)
  let waypoints = Blueprint.waypoints blueprint in
  let regions = Blueprint.regions blueprint in
  let paths = Blueprint.paths blueprint in
  let find_puppet (name : string) : PuppetExternal.t option =
    Option.map (fun agent -> PuppetExternal.from agent.puppet) (StringMap.find_opt name board.agents)
  in
  {
    send = (fun channel msg -> PostOffice.send board.post ~sender channel msg) ;
    fulfil = (fun reply answer -> PostOffice.fulfil board.post reply answer) ;
    get_waypoint = (fun name -> (find "waypoint" waypoints name).position) ;
    get_region = find "region" regions ;
    get_puppet = (fun name -> PuppetExternal.from (find "agent" board.agents name).puppet) ;
    find_puppet ;
    get_named_path = find "path" paths ;
    get_path = find_path board ;
    draw_text = (fun region_name ~fill color lines ->
      let region = find "region" regions region_name in
      if StringMap.cardinal region.components <> 1 then
        invalid_arg (Printf.sprintf "can't draw text into region \"%s\": it must have exactly one component" region_name);
      board.pending_edits <- (fun () -> draw_text board region fill color lines) :: board.pending_edits
    ) ;
    layer_size = (fun name ->
      let layer = find "layer" board.layers name in
      {
        x = Float.of_int (TileGrid.width layer.tiles * Config.char_width) ;
        y = Float.of_int (TileGrid.height layer.tiles * Config.char_height)
      }
    ) ;
    screen_size = (fun () -> board.screen_size)
  }

let find_problems (catalog : Catalog.t) (blueprint : Blueprint.t) : string list =
  (** Describe everything in [blueprint] which [catalog] doesn't define *)
  let problems = ref StringSet.empty in
  let report (problem : string) : unit = problems := StringSet.add problem !problems in
  StringMap.iter (fun layer_name tiles ->
    TileGrid.iter tiles (fun _ tile ->
      if Option.is_none (Catalog.StaticObjects.find_opt catalog.static_objects tile.object_name) then
        report (Printf.sprintf "layer \"%s\" uses an unknown static object, \"%s\"" layer_name tile.object_name)
    )
  ) (Blueprint.layers blueprint);
  StringMap.iter (fun name (agent : Blueprint.agent) ->
    if Option.is_none (Catalog.AgentClasses.find_opt catalog.agent_classes agent.agent_class) then
      report (Printf.sprintf "agent \"%s\" has an unknown class, \"%s\"" name agent.agent_class);
    if not (Blueprint.contains_pos blueprint agent.position) then
      report (Printf.sprintf "agent \"%s\" is not on the board" name)
  ) (Blueprint.agents blueprint);
  StringMap.iter (fun name (agent : Blueprint.ambient_agent) ->
    if Option.is_none (Catalog.AmbientAgentClasses.find_opt catalog.ambient_agent_classes agent.agent_class) then
      report (Printf.sprintf "ambient agent \"%s\" has an unknown class, \"%s\"" name agent.agent_class)
  ) (Blueprint.ambient_agents blueprint);
  StringSet.elements !problems

let create_layer (catalog : Catalog.t) (tiles : TileGrid.t) : layer =
  let size = TileGrid.width tiles * TileGrid.height tiles in
  let layer = { tiles = TileGrid.copy tiles ; solid = Array.make size false ; occupants = Array.make size None } in
  TileGrid.iter tiles (fun cell tile ->
    let static_object = Option.get (Catalog.StaticObjects.find_opt catalog.static_objects tile.object_name) in
    layer.solid.(index layer cell) <- not static_object.traversable
  );
  layer

let create ?(seed : int option) ~(screen_size : Vec2.t) (catalog : Catalog.t) (blueprint : Blueprint.t)
           : (t, string list) result =
  match find_problems catalog blueprint with
  | _ :: _ as problems ->
    Error problems
  | [] ->
    let rng =
      match seed with
      | Some seed -> Random.State.make [| seed |]
      | None -> Random.State.make_self_init ()
    in
    let board = {
      rng ;
      post = PostOffice.create rng ;
      static_objects = catalog.static_objects ;
      layers = StringMap.map (create_layer catalog) (Blueprint.layers blueprint) ;
      screen_size ;
      agents = StringMap.empty ;
      ambient_agents = [] ;
      region_agents = [] ;
      cameras = [] ;
      pending_edits = []
    } in

    let num_senders = ref 0 in
    let next_interface () : BoardInterface.t =
      incr num_senders;
      interface board blueprint !num_senders
    in

    let create_agent (bp : Blueprint.agent) : agent =
      let agent_class = Option.get (Catalog.AgentClasses.find_opt catalog.agent_classes bp.agent_class) in
      let puppet, controls = Puppet.create bp.name bp.position bp.color agent_class.sprite in
      let agent = {
        puppet ;
        controls ;
        runner = Agent.State.Runner.create { board = next_interface () ; me = puppet } (agent_class.initial_state ()) ;
        speed = Option.value bp.speed ~default:agent_class.speed ;
        action_meter = 0. ;
        last_result = Success ;
        events = []
      } in
      set_occupant board bp.position (Some agent);
      agent
    in
    let create_ambient_agent (bp : Blueprint.ambient_agent) : AmbientAgent.State.Runner.t =
      let agent_class =
        Option.get (Catalog.AmbientAgentClasses.find_opt catalog.ambient_agent_classes bp.agent_class)
      in
      AmbientAgent.State.Runner.create (next_interface ()) (agent_class.initial_state ())
    in
    let create_region_agent ((name, region) : string * Region.t) : region_agent option =
      Option.map (fun (agent_class : RegionAgent.region_agent_class) ->
        {
          region ;
          region_runner = RegionAgent.State.Runner.create (next_interface ()) (agent_class.initial_state ()) ;
          region_events = []
        }
      ) (Catalog.RegionAgentClasses.find_opt catalog.region_agent_classes name)
    in
    let create_camera (camera_class : CameraAgent.camera_class) : CameraAgent.State.Runner.t =
      CameraAgent.State.Runner.create (next_interface ()) (camera_class.initial_state ())
    in
    board.agents <- StringMap.map create_agent (Blueprint.agents blueprint);
    board.ambient_agents <-
      List.map (fun (_, bp) -> create_ambient_agent bp) (StringMap.to_list (Blueprint.ambient_agents blueprint));
    board.region_agents <- List.filter_map create_region_agent (StringMap.to_list (Blueprint.regions blueprint));
    board.cameras <- List.map create_camera (Catalog.CameraClasses.to_list catalog.camera_classes);
    Ok board

(* Advancing time *)

let count (condition : 'a -> bool) (items : 'a list) : int =
  (** The number of elements of [items] that satisfy [condition] *)
  List.length (List.filter condition items)

let check_subscribers (board : t) : unit =
  (** Raise an exception if a message has arrived on a channel that has the wrong number of subscribers *)
  let check (Letter (channel, _) : PostOffice.letter) : unit =
    Option.iter (fun expected ->
      let actual =
        count (fun (_, agent) -> Agent.State.Runner.subscribes_to agent.runner channel) (StringMap.to_list board.agents)
        + count (fun runner -> AmbientAgent.State.Runner.subscribes_to runner channel) board.ambient_agents
        + count (fun agent -> RegionAgent.State.Runner.subscribes_to agent.region_runner channel) board.region_agents
        + count (fun runner -> CameraAgent.State.Runner.subscribes_to runner channel) board.cameras
      in
      if actual <> expected then
        failwith (Printf.sprintf "channel \"%s\" should have %d subscriber(s), but it has %d"
          (Channel.name channel) expected actual)
    ) (Channel.expected_subscribers channel)
  in
  List.iter check (PostOffice.arrivals board.post)

let think (agent : agent) : agent Movement.request option =
  (** If [agent] is ready to act, let it decide what to do. Returns a request if it has decided to walk. *)
  let delta = agent.speed *. Config.speed *. Config.seconds_per_tick in
  agent.action_meter <- Float.min 2.0 (agent.action_meter +. delta);
  (* The tolerance keeps rounding errors from delaying actions by a tick *)
  if agent.action_meter < 1.0 -. 1e-6 then
    None
  else
    match Agent.State.Runner.resume agent.runner agent.last_result with
    | Some (Walk d) ->
      (* Carry over the excess, so that the average speed is exact even if it isn't a divisor of the tick rate *)
      agent.action_meter <- agent.action_meter -. 1.0;
      Some { agent ; target = Position.step (Puppet.get_pos agent.puppet) d }
    | Some Wait ->
      (* Waiting takes no effort: an agent that has been waiting can walk right away *)
      agent.action_meter <- 1.0;
      agent.last_result <- Success;
      None
    | None ->
      agent.action_meter <- 1.0;
      None

let act (board : t) (requests : agent Movement.request list) : unit =
  (** Perform all requested movements at once *)
  let apply ((request, outcome) : agent Movement.request * agent Movement.outcome) : unit =
    let agent = request.agent in
    let body = PuppetExternal.from agent.puppet in
    match outcome with
    | Moved ->
      let source = Puppet.get_pos agent.puppet in
      set_occupant board source None;
      set_occupant board request.target (Some agent);
      agent.controls.move request.target;
      agent.last_result <- Success;
      List.iter (fun region_agent ->
        match Region.contains region_agent.region source, Region.contains region_agent.region request.target with
        | false, true ->
          region_agent.region_events <- Entered_by body :: region_agent.region_events
        | true, false ->
          region_agent.region_events <- Exited_by body :: region_agent.region_events
        | _ ->
          ()
      ) board.region_agents
    | Hit other ->
      agent.last_result <- Failure;
      other.events <- Bumped_by body :: other.events
    | Obstructed ->
      agent.last_result <- Failure
  in
  List.iter apply (Movement.resolve board.rng ~is_open:(is_open board) ~occupant:(occupant board) requests)

let step (board : t) (keys : Key.event list) : unit =
  let letters () : PostOffice.letter list = PostOffice.arrivals board.post in
  check_subscribers board;

  (* Every agent receives what was sent to it on the last tick, and then decides what to do *)
  List.iter (fun agent ->
    let events = List.rev agent.region_events in
    agent.region_events <- [];
    RegionAgent.State.Runner.receive agent.region_runner events (letters ()) keys;
    ignore (RegionAgent.State.Runner.resume agent.region_runner Success)
  ) board.region_agents;
  List.iter (fun runner ->
    AmbientAgent.State.Runner.receive runner [] (letters ()) keys;
    ignore (AmbientAgent.State.Runner.resume runner Success)
  ) board.ambient_agents;
  List.iter (fun runner ->
    CameraAgent.State.Runner.receive runner [] (letters ()) keys;
    ignore (CameraAgent.State.Runner.resume runner Success)
  ) board.cameras;
  let requests =
    List.filter_map (fun (_, agent) ->
      let events = List.rev agent.events in
      agent.events <- [];
      Agent.State.Runner.receive agent.runner events (letters ()) keys;
      think agent
    ) (StringMap.to_list board.agents)
  in

  (* Everything takes effect at once *)
  act board requests;
  StringMap.iter (fun _ agent -> agent.controls.publish_color ()) board.agents;
  let edits = List.rev board.pending_edits in
  board.pending_edits <- [];
  List.iter (fun edit -> edit ()) edits;
  PostOffice.next_tick board.post

let stop (board : t) : unit =
  StringMap.iter (fun _ agent -> Agent.State.Runner.stop agent.runner) board.agents;
  List.iter AmbientAgent.State.Runner.stop board.ambient_agents;
  List.iter (fun agent -> RegionAgent.State.Runner.stop agent.region_runner) board.region_agents;
  List.iter CameraAgent.State.Runner.stop board.cameras

let set_screen_size (board : t) (screen_size : Vec2.t) : unit =
  board.screen_size <- screen_size

(* Observing the board *)

let puppets (board : t) : Puppet.t list =
  List.map (fun (_, agent) -> agent.puppet) (StringMap.to_list board.agents)

let state_name (board : t) (agent_name : string) : string =
  Agent.State.Runner.state_name (StringMap.find agent_name board.agents).runner

let viewports (board : t) : CameraAgent.viewport list =
  List.concat_map CameraAgent.State.Runner.view board.cameras

let draw_ambient_agents (board : t) : unit =
  List.iter AmbientAgent.State.Runner.view board.ambient_agents
