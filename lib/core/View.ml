type t = {
  pos : Vec2.t ;
  scale : float ;
}

let to_screen (view : t) (p : Vec2.t) : Vec2.t =
  Vec2.scale view.scale (Vec2.sub p view.pos)

let to_layer (view : t) (p : Vec2.t) : Vec2.t =
  Vec2.add view.pos (Vec2.scale (1. /. view.scale) p)

let cell_at (view : t) (p : Vec2.t) : Cell.t =
  let { x ; y } : Vec2.t = to_layer view p in
  {
    x = Float.to_int (Float.floor (x /. Config.char_width_f)) ;
    y = Float.to_int (Float.floor (y /. Config.char_height_f))
  }

let drag (view : t) (offset : Vec2.t) : t =
  { view with pos = Vec2.sub view.pos (Vec2.scale (1. /. view.scale) offset) }

let zoom (view : t) ~(around : Vec2.t) (scale : float) : t =
  { scale ; pos = Vec2.sub (to_layer view around) (Vec2.scale (1. /. scale) around) }
