(** The state shared by all of the editor's modes *)

type t = {
  catalog : Catalog.t ;
  assets : Assets.t ;

  mutable blueprint : Blueprint.t ;
  (** The board being edited *)

  mutable layer : string ;
  (** The name of the layer being edited *)

  mutable view : View.t ;
  (** The part of the layer on the screen *)

  mutable filename : string ;
  (** The file that the board was last saved to or loaded from, or the empty string if there isn't one *)

  mutable saved : string ;
  (** What the board looked like, in the form of a board file, when it was last saved *)

  mutable dialog : Dialog.t option ;
  (** The question that the user must answer before continuing, if any *)

  mutable notice : (string * float) option ;
  (** A message to the user, and how many more seconds it should be displayed for *)
}

val create : Assets.t -> Catalog.t -> t
(** A session for editing a new, empty board *)

val set_blueprint : t -> string -> Blueprint.t -> unit
(** [set_blueprint session filename blueprint] starts editing [blueprint], which was loaded from [filename].

    Precondition: [blueprint] has at least one layer *)

val is_modified : t -> bool
(** Has the board changed since it was last saved? *)

(** {1 The current layer} *)

val tiles : t -> TileGrid.t
(** The scenery of the current layer *)

val select_layer : t -> string -> unit
(** Start editing a different layer

    Precondition: the board has a layer with the given name *)

val position : t -> Cell.t -> Position.t
(** The position of the given cell of the current layer *)

(** {1 Communicating with the user} *)

val notify : t -> string -> unit
(** Displays a message for a few seconds *)

val ask_name : ?initial:string -> t -> string -> taken:(string -> bool) -> (string -> unit) -> unit
(** [ask_name ?initial session question ~taken f] asks the user to come up with a new name, and then calls [f]
    with the name. The user isn't allowed to choose a name for which [taken name] is true. *)

val ask_size : ?initial:int -> t -> string -> (int -> unit) -> unit
(** [ask_size ?initial session question f] asks the user for the width or height of a layer, and then calls [f] with it *)
