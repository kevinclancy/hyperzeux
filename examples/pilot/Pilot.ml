(** Plays a game without opening a window, by pressing keys and watching what happens *)

open Hyperzeux

type t = {
  board : Board.t ;
  catalog : Catalog.t ;
}

let start ?(seed : int = 1)
          ?(screen_size : Vec2.t = { x = 1600. ; y = 900. })
          (bundles : Bundle.t list)
          (blueprint : Blueprint.t) : t =
  (** Starts a game. The same seed always leads to the same game. *)
  Random.init seed;
  let catalog = Catalog.of_bundles bundles in
  match Board.create ~seed ~screen_size catalog blueprint with
  | Ok board -> { board ; catalog }
  | Error problems -> failwith (String.concat "\n" problems)

(* Letting time pass *)

let run (pilot : t) (ticks : int) : unit =
  for _ = 1 to ticks do
    Board.step pilot.board []
  done

let wait_for ?(seconds : int = 60)
             (pilot : t)
             (description : string)
             (condition : unit -> bool) : unit =
  (** Lets time pass until [condition ()] is true. Fails if it takes too long. *)
  let rec loop (ticks : int) : unit =
    if not (condition ()) then
      if ticks = 0 then failwith ("timed out while waiting for this: " ^ description)
      else begin
        run pilot 1;
        loop (ticks - 1)
      end
  in
  loop (seconds * Config.ticks_per_second)

let tap (pilot : t) (key : Key.t) : unit =
  (** Presses and releases a key, and then gives the game some time to react *)
  Board.step pilot.board [ Pressed key ; Released key ];
  run pilot 10

(* Looking around *)

let puppet (pilot : t) (name : string) : Puppet.t =
  List.find (fun puppet -> String.equal (Puppet.get_name puppet) name) (Board.puppets pilot.board)

let position (pilot : t) (name : string) : Position.t =
  Puppet.get_pos (puppet pilot name)

let state (pilot : t) (name : string) : string =
  (** The name of the state that an agent is in *)
  Board.state_name pilot.board name

let is_open (pilot : t) (cell : Cell.t) : bool =
  (** Is a cell of the world free of solid scenery and agents? *)
  let tile = TileGrid.get (Board.tiles pilot.board WorldCamera.layer) cell in
  let { traversable ; _ } : StaticObject.t =
    Option.get (Catalog.StaticObjects.find_opt pilot.catalog.static_objects tile.object_name)
  in
  traversable
  && not (List.exists
    (fun puppet -> Puppet.get_pos puppet = { layer = WorldCamera.layer ; cell })
    (Board.puppets pilot.board))

let mentions (pilot : t) (layer : string) (phrase : string) : bool =
  (** Does [phrase] appear on one of the rows of a layer? *)
  let tiles = Board.tiles pilot.board layer in
  let matches ({ x ; y } : Cell.t) : bool =
    x + String.length phrase <= TileGrid.width tiles
    && List.for_all (fun i ->
      let tile = TileGrid.get tiles { x = x + i ; y } in
      String.equal tile.object_name (AsciiFont.object_for_char phrase.[i])
    ) (List.init (String.length phrase) Fun.id)
  in
  let found = ref false in
  TileGrid.iter tiles (fun cell _ -> if matches cell then found := true);
  !found

let speaking (pilot : t) : bool =
  (** Is the speech box on the screen? *)
  List.exists
    (fun (viewport : CameraAgent.viewport) -> String.equal viewport.layer SpeechCamera.layer)
    (Board.viewports pilot.board)

(* Doing things *)

let read_speech (pilot : t) : unit =
  (** Waits for somebody to start talking, and then presses Space until they're finished *)
  wait_for pilot "somebody speaks" (fun () -> speaking pilot);
  while speaking pilot do
    tap pilot Space
  done

let press_toward (pilot : t) (d : Direction.t) : unit =
  tap pilot (match d with North -> Up | East -> Right | South -> Down | West -> Left)

let step_toward (pilot : t) (goal : Cell.t) : unit =
  (** Takes one step along a shortest route to [goal], or waits a moment if there isn't one *)
  let tiles = Board.tiles pilot.board WorldCamera.layer in
  let route =
    Hyperzeux_core.Pathfinder.find (position pilot Player.agent_name).cell goal
      ~width:(TileGrid.width tiles) ~height:(TileGrid.height tiles) ~walkable:(is_open pilot)
  in
  match route with
  | Some (d :: _) -> press_toward pilot d
  | Some [] | None -> run pilot 10

let walk_to (pilot : t) (x : int) (y : int) : unit =
  (** Walks to a cell using the arrow keys *)
  let goal : Cell.t = { x ; y } in
  let rec loop (tries : int) : unit =
    if (position pilot Player.agent_name).cell <> goal then begin
      if tries = 0 then failwith (Printf.sprintf "the player can't reach (%d, %d)" x y);
      step_toward pilot goal;
      loop (tries - 1)
    end
  in
  loop 400
