(** Builds the demo's board using code. It can be edited further using the editor. *)

open Hyperzeux
open Common

let empty : TileGrid.tile =
  { object_name = "empty" ; color = Color.white }

let draw_rectangle (tiles : TileGrid.t) ~(left : int) ~(top : int) ~(right : int) ~(bottom : int) (color : Color.t) : unit =
  (** Draws the outline of a rectangle using double lines *)
  let draw (x : int) (y : int) : unit = LineStyle.draw GlobalBundle.double_line tiles { x ; y } color in
  for x = left to right do
    draw x top;
    draw x bottom
  done;
  for y = top to bottom do
    draw left y;
    draw right y
  done

let write (tiles : TileGrid.t) (x : int) (y : int) (color : Color.t) (text : string) : unit =
  String.iteri (fun i c ->
    TileGrid.set tiles { x = x + i ; y } { object_name = AsciiFont.object_for_char c ; color }
  ) text

let decorate (tiles : TileGrid.t) : unit =
  (** Draws the scenery of the main layer *)
  let grass = Color.create 80 200 90 255 in
  (* Scatter some plants around. Each time we do this, they end up in the same places. *)
  let rng = Random.State.make [| 1 |] in
  for _ = 1 to 400 do
    let cell : Cell.t = let x = 1 + Random.State.int rng 148 in { x ; y = 1 + Random.State.int rng 98 } in
    TileGrid.set tiles cell { object_name = (if Random.State.bool rng then "plant_1" else "plant_2") ; color = grass }
  done;
  (* The edge of the world *)
  TileGrid.iter tiles (fun ({ x ; y } as cell) _ ->
    if x = 0 || y = 0 || x = 149 || y = 99 then
      TileGrid.set tiles cell { object_name = "checkered_wall" ; color = Color.create 120 110 100 255 }
  );
  (* The ruffian's courtyard, with an entrance on its west side *)
  for y = 7 to 27 do
    for x = 53 to 90 do
      TileGrid.set tiles { x ; y } empty
    done
  done;
  draw_rectangle tiles ~left:52 ~top:6 ~right:91 ~bottom:28 (Color.create 180 160 255 255);
  for y = 15 to 18 do
    TileGrid.set tiles { x = 52 ; y } empty
  done;
  TileGrid.set tiles { x = 59 ; y = 9 } { object_name = "plant_1" ; color = Color.yellow };
  write tiles 34 13 Color.skyblue "Arrow keys: walk";
  write tiles 34 14 Color.skyblue "Space: continue"

let create () : Blueprint.t =
  let blueprint = GlobalBundle.starter_board () in
  decorate (Blueprint.layer blueprint WorldCamera.layer);
  Blueprint.add_agent blueprint {
    name = "Ruffian" ;
    agent_class = Ruffian.agent_class.name ;
    color = Ruffian.agent_class.color ;
    position = Position.make WorldCamera.layer 73 14 ;
    speed = None
  };
  Blueprint.add_region blueprint "Hotspot" {
    description = "Triggers the cutscene with the ruffian" ;
    components = StringMap.singleton "0"
      ({ layer = WorldCamera.layer ; left = 56 ; top = 7 ; right = 67 ; bottom = 27 } : Region.component)
  };
  Blueprint.add_waypoint blueprint {
    name = Ruffian.hiding_place ;
    position = Position.make WorldCamera.layer 59 10 ;
    description = "The ruffian flees to here when he is scared"
  };
  Blueprint.add_path blueprint "path1" {
    description = "A tour of the courtyard" ;
    nodes = [ { x = 56 ; y = 17 } ; { x = 75 ; y = 24 } ; { x = 86 ; y = 17 } ; { x = 75 ; y = 9 } ; { x = 59 ; y = 10 } ]
  };
  blueprint
