(** Named areas of the board, made up of rectangles *)

open Common

type component = {
  layer : string ;
  (** Name of the layer that this rectangle is inside *)

  top : int ;
  (** The row of the rectangle's northmost cells *)

  left : int ;
  (** The column of the rectangle's westmost cells *)

  bottom : int ;
  (** The row of the rectangle's southmost cells *)

  right : int ;
  (** The column of the rectangle's eastmost cells *)
}
(** A rectangular subsection of a region *)

type t = {
  description : string ;
  (** A description of the region, for the level designer's benefit *)

  components : component StringMap.t ;
  (** The rectangles that constitute the region. Maps the name of each to the rectangle. *)
}

let empty : t =
  { description = "" ; components = StringMap.empty }

let component_contains (c : component) (pos : Position.t) : bool =
  (** Does rectangle [c] contain position [pos]? *)
  String.equal c.layer pos.layer
  && c.left <= pos.cell.x && pos.cell.x <= c.right
  && c.top <= pos.cell.y && pos.cell.y <= c.bottom

let contains (region : t) (pos : Position.t) : bool =
  (** Does [region] contain position [pos]? *)
  StringMap.exists (fun _ c -> component_contains c pos) region.components
