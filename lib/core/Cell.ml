(** The coordinates of a cell within some layer *)

type t = {
  x : int ;
  (** The column of the cell, where column 0 is the westmost *)

  y : int ;
  (** The row of the cell, where row 0 is the northmost *)
}

let step (cell : t) (d : Direction.t) : t =
  (** [step cell d] is the cell adjacent to [cell] in direction [d] *)
  let dx, dy = Direction.offset d in
  { x = cell.x + dx ; y = cell.y + dy }

let center (cell : t) : Vec2.t =
  (** [center cell] is the pixel at the center of [cell], relative to its layer's top-left corner *)
  {
    x = (Float.of_int cell.x +. 0.5) *. Config.char_width_f ;
    y = (Float.of_int cell.y +. 0.5) *. Config.char_height_f
  }
