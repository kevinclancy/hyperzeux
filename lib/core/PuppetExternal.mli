(** The physical body of an agent, as seen by everyone else: it can be looked at, but not touched *)

type t
(** A puppet which belongs to another agent *)

val from : Puppet.t -> t
(** [from puppet] is an external view of [puppet] *)

val get_name : t -> string
(** The name of the agent *)

val get_pos : t -> Position.t
(** The current position of the agent *)

val get_color : t -> Color.t
(** The current color of the agent *)
