type tile = {
  object_name : string ;
  color : Color.t ;
}

type t = {
  width : int ;

  height : int ;

  tiles : tile array ;
  (** Row by row: the tile at column x and row y has index [y * width + x] *)

  is_changed : Bytes.t ;
  (** For each index, '\001' if it occurs in [changed] *)

  mutable changed : int list ;
  (** The indices that have been set since the last call to [take_changes] *)

  mutable all_changed : bool ;
  (** True until the first call to [take_changes] *)
}

type changes =
  | Everything
  | Cells of Cell.t list

let index (grid : t) (cell : Cell.t) : int =
  cell.y * grid.width + cell.x

let cell_at (width : int) (i : int) : Cell.t =
  { x = i mod width ; y = i / width }

let of_tiles (width : int) (height : int) (tiles : tile array) : t =
  {
    width ;
    height ;
    tiles ;
    is_changed = Bytes.make (width * height) '\000' ;
    changed = [] ;
    all_changed = true
  }

let init ~(width : int) ~(height : int) (f : Cell.t -> tile) : t =
  let is_valid (n : int) : bool = n >= 1 && n <= Config.max_layer_size in
  if not (is_valid width && is_valid height) then
    invalid_arg
      (Printf.sprintf "a layer can't be %d by %d: both must be between 1 and %d" width height Config.max_layer_size);
  of_tiles width height (Array.init (width * height) (fun i -> f (cell_at width i)))

let create ~(width : int) ~(height : int) (tile : tile) : t =
  init ~width ~height (fun _ -> tile)

let width (grid : t) : int = grid.width
let height (grid : t) : int = grid.height

let contains (grid : t) (cell : Cell.t) : bool =
  cell.x >= 0 && cell.x < grid.width && cell.y >= 0 && cell.y < grid.height

let get (grid : t) (cell : Cell.t) : tile =
  assert (contains grid cell);
  grid.tiles.(index grid cell)

let set (grid : t) (cell : Cell.t) (tile : tile) : unit =
  assert (contains grid cell);
  let i = index grid cell in
  if grid.tiles.(i) <> tile then begin
    grid.tiles.(i) <- tile;
    if Bytes.get grid.is_changed i = '\000' then begin
      Bytes.set grid.is_changed i '\001';
      grid.changed <- i :: grid.changed
    end
  end

let copy (grid : t) : t =
  of_tiles grid.width grid.height (Array.copy grid.tiles)

let resize (grid : t) ~(width : int) ~(height : int) (tile : tile) : t =
  init ~width ~height (fun cell -> if contains grid cell then get grid cell else tile)

let iter (grid : t) (f : Cell.t -> tile -> unit) : unit =
  Array.iteri (fun i tile -> f (cell_at grid.width i) tile) grid.tiles

let take_changes (grid : t) : changes =
  let changed = grid.changed in
  grid.changed <- [];
  List.iter (fun i -> Bytes.set grid.is_changed i '\000') changed;
  if grid.all_changed then begin
    grid.all_changed <- false;
    Everything
  end
  else
    Cells (List.map (cell_at grid.width) changed)
