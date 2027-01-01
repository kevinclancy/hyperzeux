type t = {
  assets : Assets.t ;
  board : Board.t ;
  scenery : Scenery.t ;
}

let create (assets : Assets.t) (catalog : Catalog.t) (board : Board.t) : t =
  let texture_name (object_name : string) : string =
    match Catalog.StaticObjects.find_opt catalog.static_objects object_name with
    | Some static_object -> static_object.texture_name
    | None -> object_name
  in
  { assets ; board ; scenery = Scenery.create assets ~texture_name }

let cell_bounds (view : View.t) (cell : Cell.t) : Raylib.Rectangle.t =
  (** The part of the screen where [cell] is displayed *)
  let corner (x : int) (y : int) : Vec2.t =
    View.to_screen view { x = Float.of_int (x * Config.char_width) ; y = Float.of_int (y * Config.char_height) }
  in
  Rl.snap (corner cell.x cell.y) (corner (cell.x + 1) (cell.y + 1))

let draw (renderer : t) : unit =
  let { assets ; board ; scenery } = renderer in
  List.iter (fun ({ layer ; pos ; scale } : CameraAgent.viewport) ->
    let view : View.t = { pos ; scale } in
    Scenery.draw scenery layer (Board.tiles board layer) view;
    List.iter (fun puppet ->
      let pos = Puppet.get_pos puppet in
      if String.equal pos.layer layer then
        Assets.draw assets (Puppet.get_texture puppet) (cell_bounds view pos.cell) (Puppet.get_color puppet)
    ) (Board.puppets board)
  ) (Board.viewports board);
  Board.draw_ambient_agents board

let unload (renderer : t) : unit =
  Scenery.unload renderer.scenery
