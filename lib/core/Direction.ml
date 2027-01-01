(** The four directions that an agent can walk in *)

type t =
  | North
  | East
  | South
  | West

let all : t list = [ North ; East ; South ; West ]

let offset (d : t) : int * int =
  (** [offset d] is the (column, row) offset of one step in direction [d]. Rows grow southward. *)
  match d with
  | North -> (0, -1)
  | East -> (1, 0)
  | South -> (0, 1)
  | West -> (-1, 0)

let to_string (d : t) : string =
  match d with
  | North -> "north"
  | East -> "east"
  | South -> "south"
  | West -> "west"
