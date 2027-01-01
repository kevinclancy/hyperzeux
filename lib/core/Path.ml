(** Named sequences of cells, which cameras can be told to follow *)

type t = {
  description : string ;
  (** A description of the path, for the level designer's benefit *)

  nodes : Cell.t list ;
  (** The cells that the path passes through *)
}

let empty : t =
  { description = "" ; nodes = [] }
