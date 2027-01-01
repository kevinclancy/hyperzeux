(** Draws things that are visible in the editor but not in the game *)

open Common
open Raylib

let region_colors : Color.t array =
  [| Color.blue ; Color.brown ; Color.green ; Color.magenta ; Color.gold ; Color.purple ; Color.orange ; Color.pink |]

let cells (view : View.t) (a : Cell.t) (b : Cell.t) : Rectangle.t =
  (** The part of the screen covered by the rectangle of cells with [a] and [b] at opposite corners *)
  let corner (x : int) (y : int) : Vec2.t =
    View.to_screen view { x = Float.of_int (x * Config.char_width) ; y = Float.of_int (y * Config.char_height) }
  in
  Rl.snap (corner (min a.x b.x) (min a.y b.y)) (corner (max a.x b.x + 1) (max a.y b.y + 1))

let outline (view : View.t) (cell : Cell.t) (color : Color.t) : unit =
  (** Draws a box around [cell] *)
  draw_rectangle_lines_ex (cells view cell cell) 2. color

let label (view : View.t) (cell : Cell.t) (text : string) (color : Color.t) : unit =
  (** Writes [text] just below [cell] *)
  let bounds = cells view cell cell in
  let x = Float.to_int (Rectangle.x bounds) in
  let y = Float.to_int (Rectangle.y bounds +. Rectangle.height bounds) + 2 in
  draw_text text (x + 1) (y + 1) 16 Color.black;
  draw_text text x y 16 color

let grid (view : View.t) (tiles : TileGrid.t) : unit =
  (** Draws the boundary of the layer, and lines between its cells if they are large enough *)
  let color = Color.create 0 255 0 40 in
  let bounds = cells view { x = 0 ; y = 0 } { x = TileGrid.width tiles - 1 ; y = TileGrid.height tiles - 1 } in
  let left, top = Rectangle.x bounds, Rectangle.y bounds in
  let right, bottom = left +. Rectangle.width bounds, top +. Rectangle.height bounds in
  if view.scale >= 0.75 then begin
    for x = 1 to TileGrid.width tiles - 1 do
      let x = Rectangle.x (cells view { x ; y = 0 } { x ; y = 0 }) in
      draw_line_v (Vector2.create x top) (Vector2.create x bottom) color
    done;
    for y = 1 to TileGrid.height tiles - 1 do
      let y = Rectangle.y (cells view { x = 0 ; y } { x = 0 ; y }) in
      draw_line_v (Vector2.create left y) (Vector2.create right y) color
    done
  end;
  draw_rectangle_lines_ex bounds 1. (Color.create 0 255 0 160)

let agents (session : Session.t) : unit =
  StringMap.iter (fun _ (agent : Blueprint.agent) ->
    if String.equal agent.position.layer session.layer then
      let texture_name =
        match Catalog.AgentClasses.find_opt session.catalog.agent_classes agent.agent_class with
        | Some agent_class -> Sprite.texture_name agent_class.sprite South
        | None -> agent.agent_class
      in
      Assets.draw session.assets texture_name (cells session.view agent.position.cell agent.position.cell) agent.color
  ) (Blueprint.agents session.blueprint)

let waypoints (session : Session.t) : unit =
  StringMap.iter (fun name (waypoint : Blueprint.waypoint) ->
    if String.equal waypoint.position.layer session.layer then begin
      let cell = waypoint.position.cell in
      Assets.draw session.assets "global/scene/waypoint.png" (cells session.view cell cell) Hyperzeux_core.Color.green;
      label session.view cell name (color_alpha Color.white 0.7)
    end
  ) (Blueprint.waypoints session.blueprint)

let path (view : View.t) (path : Path.t) (color : Color.t) : unit =
  (** Draws the curve that a camera following [path] would travel along *)
  let to_screen (p : Vec2.t) : Vector2.t = Rl.vec2 (View.to_screen view p) in
  Option.iter (fun curve ->
    let step = 8. in
    let count = Float.to_int (Curve.length curve /. step) + 1 in
    for i = 1 to count do
      draw_line_ex
        (to_screen (Curve.at curve (Float.of_int (i - 1) *. step))) (to_screen (Curve.at curve (Float.of_int i *. step)))
        3. color
    done
  ) (Curve.through (List.map Cell.center path.nodes));
  List.iter (fun node -> draw_circle_v (to_screen (Cell.center node)) 5. color) path.nodes

let paths (session : Session.t) : unit =
  let color = color_alpha Color.yellow 0.4 in
  StringMap.iter (fun name ({ nodes ; _ } as p : Path.t) ->
    path session.view p color;
    match nodes with
    | first :: _ -> label session.view first name (color_alpha Color.yellow 0.8)
    | [] -> ()
  ) (Blueprint.paths session.blueprint)

let regions (session : Session.t) : unit =
  List.iteri (fun i (name, (region : Region.t)) ->
    let color = region_colors.(i mod Array.length region_colors) in
    StringMap.iter (fun _ (c : Region.component) ->
      if String.equal c.layer session.layer then begin
        let bounds = cells session.view { x = c.left ; y = c.top } { x = c.right ; y = c.bottom } in
        draw_rectangle_rec bounds (color_alpha color 0.2);
        label session.view { x = c.left ; y = c.bottom } name (color_alpha color 0.9)
      end
    ) region.components
  ) (StringMap.to_list (Blueprint.regions session.blueprint))
