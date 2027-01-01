type picture = {
  target : Raylib.RenderTexture.t ;

  mutable last_drawn : int ;
  (** The value of [clock] when the picture was last drawn on the screen *)
}

type layer = {
  tiles : TileGrid.t ;

  pictures : (int * int, picture) Hashtbl.t ;
  (** Each picture depicts a block of cells. Maps the column and row of each block to its picture. *)
}

type t = {
  assets : Assets.t ;
  catalog : Catalog.t ;
  texture_name : StaticObject.t -> string ;
  layers : (string, layer) Hashtbl.t ;

  mutable clock : int ;
  (** Counts the number of times that we've drawn anything *)
}

let block_size = 32
(** The width and height of each block, in cells *)

let block_width = block_size * Config.char_width
let block_height = block_size * Config.char_height

let max_pictures = 400
(** The number of pictures that a layer can have before we start to forget those that are off the screen.
    This many pictures take up about 180 megabytes. *)

let create (assets : Assets.t) (catalog : Catalog.t) ~(texture_name : StaticObject.t -> string) : t =
  { assets ; catalog ; texture_name ; layers = Hashtbl.create 4 ; clock = 0 }

let unload_layer (layer : layer) : unit =
  Hashtbl.iter (fun _ picture -> Raylib.unload_render_texture picture.target) layer.pictures;
  Hashtbl.reset layer.pictures

let unload (scenery : t) : unit =
  Hashtbl.iter (fun _ layer -> unload_layer layer) scenery.layers;
  Hashtbl.reset scenery.layers

let draw_cell (scenery : t) (tiles : TileGrid.t) ({ x ; y } as cell : Cell.t) : unit =
  (** Draw [cell] into the picture of its block, which must be the current render target *)
  let tile = TileGrid.get tiles cell in
  let left = x mod block_size * Config.char_width in
  let top = y mod block_size * Config.char_height in
  let destination =
    Raylib.Rectangle.create (Float.of_int left) (Float.of_int top) Config.char_width_f Config.char_height_f
  in
  let texture_name, see_through =
    match Catalog.StaticObjects.find_opt scenery.catalog.static_objects tile.object_name with
    | Some static_object -> (scenery.texture_name static_object, static_object.see_through)
    | None -> (tile.object_name, false)
  in
  (* Many images have a transparent background, but the layers behind this one shouldn't show through it *)
  if not see_through then Raylib.draw_rectangle_rec destination Raylib.Color.black;
  Assets.draw scenery.assets texture_name destination tile.color

let paint (scenery : t) (tiles : TileGrid.t) ((column, row) : int * int) : picture =
  (** Create a picture of the given block *)
  let target = Raylib.load_render_texture block_width block_height in
  Raylib.begin_texture_mode target;
  Raylib.clear_background Raylib.Color.blank;
  for y = row * block_size to min ((row + 1) * block_size) (TileGrid.height tiles) - 1 do
    for x = column * block_size to min ((column + 1) * block_size) (TileGrid.width tiles) - 1 do
      draw_cell scenery tiles { x ; y }
    done
  done;
  Raylib.end_texture_mode ();
  { target ; last_drawn = scenery.clock }

let retouch (scenery : t) (layer : layer) (cells : Cell.t list) : unit =
  (** Redraw the given cells in whichever pictures they appear *)
  let in_picture (cell : Cell.t) : bool = Hashtbl.mem layer.pictures (cell.x / block_size, cell.y / block_size) in
  let by_block : (int * int, Cell.t) Hashtbl.t = Hashtbl.create 16 in
  List.iter (fun (cell : Cell.t) ->
    if in_picture cell then Hashtbl.add by_block (cell.x / block_size, cell.y / block_size) cell
  ) cells;
  let blocks = List.sort_uniq compare (List.of_seq (Hashtbl.to_seq_keys by_block)) in
  List.iter (fun block ->
    Raylib.begin_texture_mode (Hashtbl.find layer.pictures block).target;
    List.iter (fun (cell : Cell.t) ->
      (* Erase the old tile first: the new one may be see-through *)
      Raylib.begin_scissor_mode
        (cell.x mod block_size * Config.char_width) (cell.y mod block_size * Config.char_height)
        Config.char_width Config.char_height;
      Raylib.clear_background Raylib.Color.blank;
      draw_cell scenery layer.tiles cell;
      Raylib.end_scissor_mode ()
    ) (Hashtbl.find_all by_block block);
    Raylib.end_texture_mode ()
  ) blocks

let find_layer (scenery : t) (name : string) (tiles : TileGrid.t) : layer =
  (** Our up-to-date pictures of the layer named [name], whose contents are [tiles] *)
  let layer =
    match Hashtbl.find_opt scenery.layers name with
    | Some layer when layer.tiles == tiles ->
      layer
    | old_layer ->
      (* We haven't seen this layer before, or it has been replaced, for example because it was resized *)
      Option.iter unload_layer old_layer;
      let layer = { tiles ; pictures = Hashtbl.create 64 } in
      Hashtbl.replace scenery.layers name layer;
      layer
  in
  begin match TileGrid.take_changes tiles with
  | Everything ->
    unload_layer layer
  | Cells cells ->
    retouch scenery layer cells
  end;
  layer

let forget_old_pictures (scenery : t) (layer : layer) : unit =
  if Hashtbl.length layer.pictures > max_pictures then
    Hashtbl.filter_map_inplace (fun _ picture ->
      if picture.last_drawn = scenery.clock then Some picture
      else begin
        Raylib.unload_render_texture picture.target;
        None
      end
    ) layer.pictures

let draw (scenery : t) (layer_name : string) (tiles : TileGrid.t) (view : View.t) : unit =
  scenery.clock <- scenery.clock + 1;
  let layer = find_layer scenery layer_name tiles in
  let blocks (length : int) : int = (length + block_size - 1) / block_size in
  let first = View.cell_at view Vec2.zero in
  let last = View.cell_at view (Rl.screen_size ()) in
  for row = max 0 (first.y / block_size) to min (last.y / block_size) (blocks (TileGrid.height tiles) - 1) do
    for column = max 0 (first.x / block_size) to min (last.x / block_size) (blocks (TileGrid.width tiles) - 1) do
      let block = (column, row) in
      let picture =
        match Hashtbl.find_opt layer.pictures block with
        | Some picture ->
          picture
        | None ->
          let picture = paint scenery tiles block in
          Hashtbl.add layer.pictures block picture;
          picture
      in
      picture.last_drawn <- scenery.clock;
      let corner (column : int) (row : int) : Vec2.t =
        View.to_screen view { x = Float.of_int (column * block_width) ; y = Float.of_int (row * block_height) }
      in
      (* Render textures are stored upside down, hence the negative height *)
      let source = Raylib.Rectangle.create 0. 0. (Float.of_int block_width) (Float.of_int (- block_height)) in
      Raylib.draw_texture_pro
        (Raylib.RenderTexture.texture picture.target) source
        (Rl.snap (corner column row) (corner (column + 1) (row + 1)))
        (Raylib.Vector2.create 0. 0.) 0. Raylib.Color.white
    done
  done;
  forget_old_pictures scenery layer
