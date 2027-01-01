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
