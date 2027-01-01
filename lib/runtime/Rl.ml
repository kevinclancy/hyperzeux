(** Converts our types to raylib's. Our own types don't depend on raylib so that games can be tested without it. *)

let color (c : Color.t) : Raylib.Color.t =
  Raylib.Color.create (Color.r c) (Color.g c) (Color.b c) (Color.a c)

let of_color (c : Raylib.Color.t) : Color.t =
  Raylib.Color.(Color.create (r c) (g c) (b c) (a c))

let vec2 (v : Vec2.t) : Raylib.Vector2.t =
  Raylib.Vector2.create v.x v.y

let of_vec2 (v : Raylib.Vector2.t) : Vec2.t =
  { x = Raylib.Vector2.x v ; y = Raylib.Vector2.y v }

let contains (r : Raylib.Rectangle.t) (p : Vec2.t) : bool =
  (** Is [p] inside of [r]? *)
  let open Raylib.Rectangle in
  x r <= p.x && p.x < x r +. width r && y r <= p.y && p.y < y r +. height r

let screen_size () : Vec2.t =
  (** The current dimensions of the window *)
  { x = Float.of_int (Raylib.get_screen_width ()) ; y = Float.of_int (Raylib.get_screen_height ()) }

let snap (top_left : Vec2.t) (bottom_right : Vec2.t) : Raylib.Rectangle.t =
  (** The rectangle between the given corners, rounded to whole pixels. Because both corners are rounded, rectangles
      that share an edge still do afterward: there won't be any gaps between them. *)
  let left, top = Float.round top_left.x, Float.round top_left.y in
  Raylib.Rectangle.create left top (Float.round bottom_right.x -. left) (Float.round bottom_right.y -. top)
