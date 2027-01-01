(** Small boards, described using text, for trying out agents *)

open Common

let layer = "main"

let pos (x : int) (y : int) : Position.t =
  Position.make layer x y

let static_objects : StaticObject.t list = [
  StaticObject.create Catalog.empty_object_name "empty.png" ~traversable:true ;
  StaticObject.create "wall" "wall.png" ~traversable:false
]

let bundle : Bundle.t =
  { (Bundle.empty "sandbox") with static_objects ; ascii_fonts = [ AsciiFont.standard ] }

let agent_class ?(speed : float = 6.) (name : string) (initial_state : unit -> Agent.State.t) : Agent.agent_class =
  (** An agent class named [name]. By default, its agents act on every tick. *)
  { name ; sprite = Still "agent.png" ; color = Color.white ; speed ; initial_state }

let scripted ?(speed : float option) (name : string) (script : Agent.context -> unit) : Agent.agent_class =
  (** An agent class with a single state that runs [script] *)
  agent_class ?speed name (fun () ->
    Agent.State.create { (Agent.State.empty "Scripted") with script = (fun context () -> script context) } ()
  )

let blueprint ?(waypoints : (string * Position.t) list = [])
              ?(regions : (string * (int * int * int * int)) list = [])
              ?(paths : (string * (int * int) list) list = [])
              ?(ambient_agents : string list = [])
              (agents : (char * string) list)
              (rows : string list) : Blueprint.t =
  (** [blueprint agents rows] is a board with a single layer, in which each string of [rows] describes a row:

      * ['#'] is a wall

      * Each character listed in [agents] is an agent, named after that character. [agents] says what its class is.

      * Anything else is empty

      ## Parameters

      * [regions] - The name of each region, along with its left, top, right, and bottom edges

      * [ambient_agents] - The classes to create ambient agents of *)
  let bp = Blueprint.create () in
  let rows = Array.of_list rows in
  let tiles =
    TileGrid.init ~width:(String.length rows.(0)) ~height:(Array.length rows) (fun { x ; y } ->
      { object_name = (if rows.(y).[x] = '#' then "wall" else Catalog.empty_object_name) ; color = Color.white }
    )
  in
  Blueprint.add_layer bp layer tiles;
  Array.iteri (fun y row ->
    String.iteri (fun x c ->
      Option.iter (fun agent_class ->
        Blueprint.add_agent bp {
          name = String.make 1 c ; agent_class ; color = Color.white ; position = pos x y ; speed = None
        }
      ) (List.assoc_opt c agents)
    ) row
  ) rows;
  List.iter (fun (name, position) -> Blueprint.add_waypoint bp { name ; position ; description = "" }) waypoints;
  List.iter (fun (name, (left, top, right, bottom)) ->
    Blueprint.add_region bp name {
      description = "" ; components = StringMap.singleton "all" ({ layer ; left ; top ; right ; bottom } : Region.component)
    }
  ) regions;
  List.iter (fun (name, nodes) ->
    Blueprint.add_path bp name { description = "" ; nodes = List.map (fun (x, y) : Cell.t -> { x ; y }) nodes }
  ) paths;
  List.iter (fun agent_class -> Blueprint.add_ambient_agent bp { name = agent_class ; agent_class }) ambient_agents;
  bp

let screen_size : Vec2.t = { x = 640. ; y = 560. }

let start ?(seed : int = 0) (bundles : Bundle.t list) (bp : Blueprint.t) : Board.t =
  (** Starts a game, failing if there is anything wrong with the blueprint *)
  match Board.create ~seed ~screen_size (Catalog.of_bundles bundles) bp with
  | Ok board -> board
  | Error problems -> failwith (String.concat "; " problems)

let run (board : Board.t) (ticks : int) : unit =
  (** Advances [board] by [ticks] ticks without pressing any keys *)
  for _ = 1 to ticks do
    Board.step board []
  done

let run_until ?(limit : int = 10_000) (board : Board.t) (condition : unit -> bool) : int =
  (** Advances [board] until [condition ()] is true and returns the number of ticks it took. Fails after [limit] ticks. *)
  let rec loop (ticks : int) : int =
    if condition () then ticks
    else if ticks >= limit then failwith "the condition never became true"
    else begin
      Board.step board [];
      loop (ticks + 1)
    end
  in
  loop 0

let puppet (board : Board.t) (name : string) : Puppet.t =
  List.find (fun puppet -> String.equal (Puppet.get_name puppet) name) (Board.puppets board)

let cell (board : Board.t) (name : string) : int * int =
  (** The column and row of the agent named [name] *)
  let { x ; y } : Cell.t = (Puppet.get_pos (puppet board name)).cell in
  (x, y)

let coordinates : (int * int) Alcotest.testable =
  Alcotest.(pair int int)
