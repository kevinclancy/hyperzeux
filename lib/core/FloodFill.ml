(** Finds the area that the editor's fill tool should paint *)

let area (grid : TileGrid.t) (start : Cell.t) : Cell.t list =
  (** [area grid start] lists the cells that can be reached from [start] by stepping north, east, south,
      and west across tiles identical to the one at [start]. Each cell is listed once.

      Steps are never diagonal, so a fill can't leak between two walls that touch at a corner.

      Precondition: [TileGrid.contains grid start] *)
  let tile = TileGrid.get grid start in
  let visited = Hashtbl.create 64 in
  let to_visit = Queue.create () in
  let visit (cell : Cell.t) : unit =
    if TileGrid.contains grid cell && not (Hashtbl.mem visited cell) && TileGrid.get grid cell = tile then begin
      Hashtbl.add visited cell ();
      Queue.add cell to_visit
    end
  in
  visit start;
  let rec loop (reached : Cell.t list) : Cell.t list =
    match Queue.take_opt to_visit with
    | None ->
      reached
    | Some cell ->
      List.iter (fun d -> visit (Cell.step cell d)) Direction.all;
      loop (cell :: reached)
  in
  loop []
