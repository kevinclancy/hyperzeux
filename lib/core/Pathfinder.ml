(* A* search. The heuristic (Manhattan distance) never overestimates and changes by at most one per step,
   so the first time that a cell is popped from the queue we have found a shortest path to it. *)

let find ~(width : int) ~(height : int) ~(walkable : Cell.t -> bool) (start : Cell.t) (goal : Cell.t)
         : Direction.t list option =
  let index (cell : Cell.t) : int = cell.y * width + cell.x in
  let in_grid (cell : Cell.t) : bool =
    cell.x >= 0 && cell.x < width && cell.y >= 0 && cell.y < height
  in
  let heuristic (cell : Cell.t) : int =
    abs (cell.x - goal.x) + abs (cell.y - goal.y)
  in

  let distance = Array.make (width * height) max_int in
  (** The length of the shortest path discovered so far from [start] to each cell *)

  let arrived_by : (Cell.t * Direction.t) option array = Array.make (width * height) None in
  (** The last step of the shortest path discovered so far to each cell: where it came from, and which way it went *)

  let finished = Array.make (width * height) false in
  (** Whether each cell has already been popped *)

  let to_visit = PriorityQueue.create () in

  let rec trace_back (cell : Cell.t) (rest : Direction.t list) : Direction.t list =
    match arrived_by.(index cell) with
    | Some (previous, d) ->
      trace_back previous (d :: rest)
    | None ->
      rest
  in

  let visit_neighbor (cell : Cell.t) (d : Direction.t) : unit =
    let neighbor = Cell.step cell d in
    if in_grid neighbor then begin
      let new_distance = distance.(index cell) + 1 in
      if new_distance < distance.(index neighbor) && walkable neighbor then begin
        distance.(index neighbor) <- new_distance;
        arrived_by.(index neighbor) <- Some (cell, d);
        PriorityQueue.push to_visit (new_distance + heuristic neighbor) neighbor
      end
    end
  in

  let rec search () : Direction.t list option =
    match PriorityQueue.pop to_visit with
    | None ->
      None
    | Some (_, cell) when cell = goal ->
      Some (trace_back goal [])
    | Some (_, cell) ->
      if not finished.(index cell) then begin
        finished.(index cell) <- true;
        List.iter (visit_neighbor cell) Direction.all
      end;
      search ()
  in

  distance.(index start) <- 0;
  PriorityQueue.push to_visit (heuristic start) start;
  search ()
