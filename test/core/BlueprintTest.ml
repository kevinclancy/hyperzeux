open Common
open Property

let layer_names = [ "main" ; "speech_box" ; "attic" ]

let blueprint : Blueprint.t generator =
  (** A blueprint containing a little bit of everything *)
  fun rng ->
    let bp = Blueprint.create () in
    let names = List.filteri (fun i _ -> i = 0 || bool rng) layer_names in
    List.iter (fun name -> Blueprint.add_layer bp name (TileGridTest.grid rng)) names;
    let position () : Position.t =
      let layer = one_of names rng in
      { layer ; cell = TileGridTest.cell_of (Blueprint.layer bp layer) rng }
    in
    let times (f : string -> unit) : unit = List.iter f (list 5 string rng) in
    times (fun name ->
      let speed = if bool rng then Some (Float.of_int (int 1 100 rng) /. 7.) else None in
      Blueprint.add_agent bp { name ; agent_class = string rng ; color = color rng ; position = position () ; speed }
    );
    times (fun name -> Blueprint.add_ambient_agent bp { name ; agent_class = string rng });
    times (fun name -> Blueprint.add_waypoint bp { name ; position = position () ; description = string rng });
    times (fun name ->
      let component () : string * Region.component =
        let { layer ; cell } : Position.t = position () in
        let tiles = Blueprint.layer bp layer in
        let right = int cell.x (TileGrid.width tiles - 1) rng in
        (string rng, { layer ; left = cell.x ; top = cell.y ; right ; bottom = int cell.y (TileGrid.height tiles - 1) rng })
      in
      let components = StringMap.of_list (List.init (int 0 3 rng) (fun _ -> component ())) in
      Blueprint.add_region bp name { description = string rng ; components }
    );
    times (fun name ->
      let nodes = List.init (int 0 5 rng) (fun _ -> (position ()).cell) in
      Blueprint.add_path bp name { description = string rng ; nodes }
    );
    bp

let contents (bp : Blueprint.t) =
  (** Everything in [bp], in a form that can be compared using [=] *)
  let layer (tiles : TileGrid.t) = (TileGrid.width tiles, TileGrid.height tiles, TileGridTest.to_list tiles) in
  let region (r : Region.t) = (r.description, StringMap.to_list r.components) in
  ( StringMap.to_list (StringMap.map layer (Blueprint.layers bp)),
    StringMap.to_list (Blueprint.agents bp),
    StringMap.to_list (Blueprint.ambient_agents bp),
    StringMap.to_list (Blueprint.waypoints bp),
    StringMap.to_list (StringMap.map region (Blueprint.regions bp)),
    StringMap.to_list (Blueprint.paths bp) )

let check_consistent (bp : Blueprint.t) : unit =
  (** Checks the laws of [Blueprint] *)
  let positions = List.map (fun (_, (a : Blueprint.agent)) -> a.position) (StringMap.to_list (Blueprint.agents bp)) in
  let waypoints = List.map (fun (_, (w : Blueprint.waypoint)) -> w.position) (StringMap.to_list (Blueprint.waypoints bp)) in
  let distinct (ps : Position.t list) : bool = List.length ps = List.length (List.sort_uniq compare ps) in
  check_true "agents have distinct positions" (distinct positions);
  check_true "waypoints have distinct positions" (distinct waypoints);
  List.iter (fun pos -> check_true "on the board" (Blueprint.contains_pos bp pos)) (positions @ waypoints);
  StringMap.iter (fun _ (region : Region.t) ->
    StringMap.iter (fun _ (c : Region.component) ->
      check_true "component is not empty" (c.left <= c.right && c.top <= c.bottom);
      check_true "component is on the board" (
        Blueprint.contains_pos bp (Position.make c.layer c.left c.top)
        && Blueprint.contains_pos bp (Position.make c.layer c.right c.bottom)
      )
    ) region.components
  ) (Blueprint.regions bp)

let cases : unit Alcotest.test_case list = [
  holds "adding things keeps the blueprint consistent" blueprint check_consistent ;

  holds "removing a layer keeps the blueprint consistent" (pair blueprint (one_of layer_names)) (fun (bp, name) ->
    Blueprint.remove_layer bp name;
    check_consistent bp
  ) ;

  holds "resizing a layer keeps the blueprint consistent" (pair blueprint (pair (int 1 14) (int 1 14)))
    (fun (bp, (width, height)) ->
      Blueprint.resize_layer bp "main" ~width ~height { object_name = "empty" ; color = Color.white };
      check_consistent bp
    )
]
