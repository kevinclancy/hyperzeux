(** A location in the game world: a cell of a particular layer *)

type t = {
  layer : string ;
  (** The name of the layer that this position is in *)

  cell : Cell.t ;
  (** The cell within that layer *)
}

let make (layer : string) (x : int) (y : int) : t =
  { layer ; cell = { x ; y } }

let step (pos : t) (d : Direction.t) : t =
  (** [step pos d] is the position adjacent to [pos] in direction [d] *)
  { pos with cell = Cell.step pos.cell d }
