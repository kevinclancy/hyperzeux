(** The physical body of an agent, as seen by the agent itself.

    An agent can freely change its own appearance. Its position, however, belongs to the environment: to move, an agent must
    request it by submitting a [Walk] action, which the environment may refuse. *)

type t
(** A puppet *)

type controls = {
  move : Position.t -> unit ;
  (** Changes the position of the puppet *)

  publish_color : unit -> unit ;
  (** Lets other agents notice the puppet's current color *)
}
(** Powers over a particular puppet that are reserved for the environment *)

val create : string -> Position.t -> Color.t -> Sprite.t -> t * controls
(** [create name pos color sprite] creates a puppet along with its controls, which the board keeps to itself *)

val get_name : t -> string
(** The name of the agent, which is unique within its board *)

val get_pos : t -> Position.t
(** The current position of the agent *)

val get_color : t -> Color.t
(** The current color of the agent *)

val set_color : t -> Color.t -> unit
(** Change the color of the agent. Other agents will notice on the next tick. *)

val get_public_color : t -> Color.t
(** The color that other agents believe the agent to be *)

val get_facing : t -> Direction.t
(** The direction that the agent currently faces *)

val set_facing : t -> Direction.t -> unit
(** Turn the agent without moving it *)

val set_sprite : t -> Sprite.t -> unit
(** Change what the agent looks like when facing each direction *)

val set_texture : t -> string -> unit
(** [set_texture puppet name] makes the agent look like the texture named [name] regardless of the direction it faces *)

val get_texture : t -> string
(** The name of the texture currently depicting the agent *)
