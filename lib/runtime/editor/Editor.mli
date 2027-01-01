(** The level editor *)

type t

val create : Assets.t -> Catalog.t -> t
(** [create assets catalog] is an editor containing an empty board, which can be filled with the contents of [catalog] *)

val open_file : t -> string -> (unit, string) result
(** [open_file editor filename] starts editing the board stored in a file, or returns [Error reason] if it can't be read *)

type request =
  | Continue
  (** Keep editing *)
  | Play of Blueprint.t
  (** The user wants to play the board that they are editing *)

val frame : t -> Input.t -> float -> request
(** [frame editor input seconds] draws the editor and responds to [input], where [seconds] is the amount of time that has passed
    since the previous frame.

    Precondition: called between [Raylib.begin_drawing] and [Raylib.end_drawing] *)

val explain : t -> string list -> unit
(** [explain editor lines] displays [lines] until the user has read them *)

val confirm_quit : t -> (unit -> unit) -> unit
(** [confirm_quit editor quit] calls [quit] unless there are unsaved changes that the user would rather not lose *)

val unload : t -> unit
(** Frees the resources used by the editor *)
