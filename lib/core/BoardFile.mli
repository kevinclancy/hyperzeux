(** Saves and loads blueprints.

    Each layer is stored as a palette of the distinct tiles that occur in it, followed by the sequence of palette indices
    read row by row, in which runs of equal indices are collapsed. Since most of a typical board is empty space and
    straight walls, this is hundreds of times smaller than listing every cell.
    The format is described in docs/board-format.md. *)

val encode : Blueprint.t -> string
(** [encode bp] is the contents of a board file storing [bp] *)

val decode : string -> (Blueprint.t, string) result
(** [decode data] is the blueprint stored in [data], the contents of a board file. Files saved by the original version
    of Hyperzeux are understood as well. Returns [Error reason] if [data] can't be understood. *)

val save : Blueprint.t -> string -> (unit, string) result
(** [save bp filename] stores [bp] in a file. If anything goes wrong, a file that
    was already there is left untouched, and the result is [Error reason]. *)

val load : string -> (Blueprint.t, string) result
(** [load filename] is the blueprint stored in a file, or [Error reason] if it can't be read *)

(* LAW:
   decode (encode bp) = Ok bp', where bp' has the same contents as bp
*)

(* LAW:
   decode returns for every string, rather than raising an exception
*)
