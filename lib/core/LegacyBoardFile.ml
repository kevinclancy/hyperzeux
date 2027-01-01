open Common

exception Malformed of string

type source = {
  data : string ;
  mutable position : int ;
}

let read_int (source : source) : int =
  if source.position + 4 > String.length source.data then raise (Malformed "the file ends too early");
  let n = Int32.to_int (String.get_int32_be source.data source.position) in
  source.position <- source.position + 4;
  n

let read_string (source : source) : string =
  let length = read_int source in
  if length < 0 || source.position + length > String.length source.data then
    raise (Malformed "the file ends in the middle of some text");
  let s = String.sub source.data source.position length in
  source.position <- source.position + length;
  s

let read_color (source : source) : Color.t =
  let r = read_int source in
  let g = read_int source in
  let b = read_int source in
  let a = read_int source in
  Color.create r g b a

let read_tile (source : source) : TileGrid.tile =
  let object_name = read_string source in
  let color = read_color source in
  { object_name ; color }

let read_layer (source : source) : string * TileGrid.t =
  let name = read_string source in
  let width = read_int source in
  let height = read_int source in
  let blank : TileGrid.tile = { object_name = Catalog.empty_object_name ; color = Color.white } in
  let tiles = TileGrid.create ~width ~height blank in
  for x = 0 to width - 1 do
    for y = 0 to height - 1 do
      TileGrid.set tiles { x ; y } (read_tile source)
    done
  done;
  (name, TileGrid.copy tiles)

let read_agent (source : source) : Blueprint.agent =
  let agent_class = read_string source in
  let name = read_string source in
  let x = read_int source in
  let y = read_int source in
  let layer = read_string source in
  let _texture_name = read_string source in
  let color = read_color source in
  { name ; agent_class ; color ; position = Position.make layer x y ; speed = None }

let read_ambient_agent (source : source) : Blueprint.ambient_agent =
  let agent_class = read_string source in
  let name = read_string source in
  { name ; agent_class }

let read_waypoint (source : source) : Blueprint.waypoint =
  let name = read_string source in
  let layer = read_string source in
  let x = read_int source in
  let y = read_int source in
  let description = read_string source in
  { name ; position = Position.make layer x y ; description }

let read_list (source : source) (read_item : source -> 'a) : 'a list =
  let rec loop (count : int) (items : 'a list) : 'a list =
    if count <= 0 then List.rev items
    else
      let item = read_item source in
      loop (count - 1) (item :: items)
  in
  loop (read_int source) []

let read_region (source : source) : string * Region.t =
  let read_component (source : source) : string * Region.component =
    let name = read_string source in
    let layer = read_string source in
    let top = read_int source in
    let left = read_int source in
    let bottom = read_int source in
    let right = read_int source in
    (name, { layer ; top ; left ; bottom ; right })
  in
  let name = read_string source in
  let description = read_string source in
  let components = StringMap.of_list (read_list source read_component) in
  (name, { description ; components })

let read_path (source : source) : string * Path.t =
  let read_node (source : source) : Cell.t =
    let x = read_int source in
    let y = read_int source in
    { x ; y }
  in
  let name = read_string source in
  let description = read_string source in
  let nodes = read_list source read_node in
  (name, { description ; nodes })

let read_section (source : source) (read_item : source -> 'a) : 'a list =
  (** Like [read_list], but returns an empty list if we've reached the end of the file. The format gained
      sections over time, so the last few are missing from the oldest files. *)
  if source.position = String.length source.data then [] else read_list source read_item

let decode (data : string) : (Blueprint.t, string) result =
  let source = { data ; position = 0 } in
  let read () : Blueprint.t =
    let bp = Blueprint.create () in
    let check (pos : Position.t) (name : string) : unit =
      if not (Blueprint.contains_pos bp pos) then
        raise (Malformed (Printf.sprintf "\"%s\" is not inside of a layer" name))
    in
    let add_layer ((name, tiles) : string * TileGrid.t) : unit =
      if StringMap.mem name (Blueprint.layers bp) then raise (Malformed "two layers share a name");
      Blueprint.add_layer bp name tiles
    in
    let add_agent (agent : Blueprint.agent) : unit =
      check agent.position agent.name;
      Blueprint.add_agent bp agent
    in
    let add_waypoint (waypoint : Blueprint.waypoint) : unit =
      check waypoint.position waypoint.name;
      Blueprint.add_waypoint bp waypoint
    in
    List.iter add_layer (read_list source read_layer);
    List.iter add_agent (read_section source read_agent);
    List.iter (Blueprint.add_ambient_agent bp) (read_section source read_ambient_agent);
    List.iter add_waypoint (read_section source read_waypoint);
    List.iter (fun (name, region) -> Blueprint.add_region bp name region) (read_section source read_region);
    List.iter (fun (name, path) -> Blueprint.add_path bp name path) (read_section source read_path);
    if source.position <> String.length data then raise (Malformed "there is unexpected data at the end");
    bp
  in
  match read () with
  | bp ->
    if StringMap.is_empty (Blueprint.layers bp) then Error "there are no layers" else Ok bp
  | exception (Malformed reason | Invalid_argument reason) ->
    Error reason
