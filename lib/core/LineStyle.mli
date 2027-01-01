(** Sets of static objects that fit together to form lines, such as the walls of a building *)

type t
(** A line style *)

val create : string -> piece_name:(string -> string) -> t
(** [create name ~piece_name] is a line style named [name].

    There are twelve pieces, each identified by a four-letter suffix which says whether the piece connects to the north
    (n), east (e), south (s), and west (w), with an x for each side that it doesn't connect to. For example, the suffix of
    a corner connecting north and east is "nexx". [piece_name suffix] is the name of the static object for that piece. *)

val suffixes : string list
(** The suffix of each piece *)

val name : t -> string
(** The name of the line style *)

val is_piece : t -> string -> bool
(** [is_piece style object_name] Is [object_name] the name of one of the pieces of [style]? *)

val piece : t -> n:bool -> e:bool -> s:bool -> w:bool -> string
(** [piece style ~n ~e ~s ~w] is the name of the static object that connects to the given sides.
    A line that ends, i.e. connects to only one side, is depicted using a straight piece. *)

val draw : t -> TileGrid.t -> Cell.t -> Color.t -> unit
(** [draw style grid cell color] adds [cell] to the lines drawn on [grid] in this style, connecting
    it to the adjacent cells which already contain lines of the same style.

    Precondition: [TileGrid.contains grid cell] *)

(* LAW:
   For all styles and sides, is_piece style (piece style ~n ~e ~s ~w) = true
*)

(* LAW:
   Regardless of the order that a set of cells is drawn in, the result is the same
*)
