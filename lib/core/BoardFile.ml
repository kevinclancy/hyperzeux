open Common

let magic = "HZXB"
(** The first four bytes of every board file. Files saved by the original version of Hyperzeux start with
    the number of layers as a 32 bit integer, so they can't be mistaken for these. *)

let version = 1

let malformed (reason : string) : 'a =
  invalid_arg reason

let color : Color.t Codec.t =
  Codec.convert Color.to_int Color.of_int Codec.int

let cell : Cell.t Codec.t =
  Codec.(convert
    (fun ({ x ; y } : Cell.t) -> (x, y))
    (fun (x, y) : Cell.t -> { x ; y })
    (pair int int))

let position : Position.t Codec.t =
  Codec.(convert
    (fun ({ layer ; cell } : Position.t) -> (layer, cell))
    (fun (layer, cell) : Position.t -> { layer ; cell })
    (pair string cell))

let tile : TileGrid.tile Codec.t =
  Codec.(convert
    (fun ({ object_name ; color } : TileGrid.tile) -> (object_name, color))
    (fun (object_name, color) : TileGrid.tile -> { object_name ; color })
    (pair string color))

let tile_grid : TileGrid.t Codec.t =
  let to_palette (grid : TileGrid.t) : int * (TileGrid.tile list * int array) =
    let index_of : (TileGrid.tile, int) Hashtbl.t = Hashtbl.create 64 in
    let palette = ref [] in
    let indices = Array.make (TileGrid.width grid * TileGrid.height grid) 0 in
    TileGrid.iter grid (fun { x ; y } tile ->
      let index =
        match Hashtbl.find_opt index_of tile with
        | Some index ->
          index
        | None ->
          let index = Hashtbl.length index_of in
          Hashtbl.add index_of tile index;
          palette := tile :: !palette;
          index
      in
      indices.(y * TileGrid.width grid + x) <- index
    );
    (TileGrid.width grid, (List.rev !palette, indices))
  in
  let of_palette ((width, (palette, indices)) : int * (TileGrid.tile list * int array)) : TileGrid.t =
    let palette = Array.of_list palette in
    if width <= 0 || Array.length indices mod width <> 0 then malformed "a layer isn't rectangular";
    TileGrid.init ~width ~height:(Array.length indices / width) (fun { x ; y } ->
      let index = indices.(y * width + x) in
      if index < 0 || index >= Array.length palette then malformed "a layer contains an unknown tile";
      palette.(index)
    )
  in
  Codec.(convert to_palette of_palette (pair int (pair (list tile) (runs int))))

let agent : Blueprint.agent Codec.t =
  Codec.(convert
    (fun ({ name ; agent_class ; color ; position ; speed } : Blueprint.agent) ->
      ((name, agent_class), (color, (position, speed))))
    (fun ((name, agent_class), (color, (position, speed))) : Blueprint.agent ->
      { name ; agent_class ; color ; position ; speed })
    (pair (pair string string) (pair color (pair position (option float)))))

let ambient_agent : Blueprint.ambient_agent Codec.t =
  Codec.(convert
    (fun ({ name ; agent_class } : Blueprint.ambient_agent) -> (name, agent_class))
    (fun (name, agent_class) : Blueprint.ambient_agent -> { name ; agent_class })
    (pair string string))

let waypoint : Blueprint.waypoint Codec.t =
  Codec.(convert
    (fun ({ name ; position ; description } : Blueprint.waypoint) -> (name, (position, description)))
    (fun (name, (position, description)) : Blueprint.waypoint -> { name ; position ; description })
    (pair string (pair position string)))

let component : Region.component Codec.t =
  Codec.(convert
    (fun ({ layer ; top ; left ; bottom ; right } : Region.component) -> (layer, ((top, left), (bottom, right))))
    (fun (layer, ((top, left), (bottom, right))) : Region.component -> { layer ; top ; left ; bottom ; right })
    (pair string (pair (pair int int) (pair int int))))

let region : Region.t Codec.t =
  Codec.(convert
    (fun ({ description ; components } : Region.t) -> (description, components))
    (fun (description, components) : Region.t -> { description ; components })
    (pair string (map component)))

let path : Path.t Codec.t =
  Codec.(convert
    (fun ({ description ; nodes } : Path.t) -> (description, nodes))
    (fun (description, nodes) : Path.t -> { description ; nodes })
    (pair string (list cell)))

let values (m : 'a StringMap.t) : 'a list =
  List.map snd (StringMap.to_list m)

let blueprint : Blueprint.t Codec.t =
  let to_parts (bp : Blueprint.t) =
    ((Blueprint.layers bp, values (Blueprint.agents bp)),
     ((values (Blueprint.ambient_agents bp), values (Blueprint.waypoints bp)),
      (Blueprint.regions bp, Blueprint.paths bp)))
  in
  let of_parts ((layers, agents), ((ambient_agents, waypoints), (regions, paths))) : Blueprint.t =
    let bp = Blueprint.create () in
    let check (pos : Position.t) (name : string) : unit =
      if not (Blueprint.contains_pos bp pos) then
        malformed (Printf.sprintf "\"%s\" is not inside of a layer" name)
    in
    if StringMap.is_empty layers then malformed "there are no layers";
    StringMap.iter (Blueprint.add_layer bp) layers;
    List.iter (fun (agent : Blueprint.agent) -> check agent.position agent.name; Blueprint.add_agent bp agent) agents;
    List.iter (Blueprint.add_ambient_agent bp) ambient_agents;
    List.iter (fun (waypoint : Blueprint.waypoint) ->
      check waypoint.position waypoint.name;
      Blueprint.add_waypoint bp waypoint
    ) waypoints;
    StringMap.iter (Blueprint.add_region bp) regions;
    StringMap.iter (Blueprint.add_path bp) paths;
    bp
  in
  Codec.(convert to_parts of_parts
    (pair
      (pair (map tile_grid) (list agent))
      (pair (pair (list ambient_agent) (list waypoint)) (pair (map region) (map path)))))

let encode (bp : Blueprint.t) : string =
  magic ^ String.make 1 (Char.chr version) ^ Codec.encode blueprint bp

let decode (data : string) : (Blueprint.t, string) result =
  let header_length = String.length magic + 1 in
  if not (String.starts_with ~prefix:magic data) then
    LegacyBoardFile.decode data
  else if String.length data < header_length then
    Error "the file ends too early"
  else if Char.code data.[header_length - 1] <> version then
    Error "the file was saved by a newer version of Hyperzeux"
  else
    Codec.decode blueprint (String.sub data header_length (String.length data - header_length))

let save (bp : Blueprint.t) (filename : string) : (unit, string) result =
  (* Write to a temporary file first, so that a crash can't leave us with half of a board *)
  let temporary = filename ^ ".tmp" in
  try
    Out_channel.with_open_bin temporary (fun chan -> Out_channel.output_string chan (encode bp));
    Sys.rename temporary filename;
    Ok ()
  with Sys_error reason ->
    (try Sys.remove temporary with Sys_error _ -> ());
    Error reason

let load (filename : string) : (Blueprint.t, string) result =
  match In_channel.with_open_bin filename In_channel.input_all with
  | data ->
    decode data
  | exception Sys_error reason ->
    Error reason
