(** The design of a board: where everything is at the beginning of the game.

    A blueprint is what the editor edits and what board files store. Use [Board.create] to start playing one. *)

open Common

type agent = {
  name : string ;
  (** A unique name for the agent *)

  agent_class : string ;
  (** The name of the agent's class *)

  color : Color.t ;
  (** The starting color of the agent *)

  position : Position.t ;
  (** The starting position of the agent *)

  speed : float option ;
  (** The speed of the agent, or [None] to use the default speed of its class *)
}

type ambient_agent = {
  name : string ;
  (** A unique name for the ambient agent *)

  agent_class : string ;
  (** The name of the ambient agent's class *)
}

type waypoint = {
  name : string ;
  (** The name of the waypoint *)

  position : Position.t ;
  (** The position of the waypoint *)

  description : string ;
  (** A description of the waypoint, for the level designer's benefit *)
}

type t
(** A mutable blueprint *)

val create : unit -> t
(** A blueprint without any layers *)

(** {1 Layers} *)

val add_layer : t -> string -> TileGrid.t -> unit
(** [add_layer bp name tiles] adds a layer with the given name and scenery.

    Precondition: [bp] has no layer named [name] *)

val remove_layer : t -> string -> unit
(** [remove_layer bp name] removes a layer along with all of the agents, waypoints, and region components on it *)

val resize_layer : t -> string -> width:int -> height:int -> TileGrid.tile -> unit
(** [resize_layer bp name ~width ~height tile] changes the dimensions of a layer, keeping its top-left corner fixed
    and filling any new cells with [tile]. Agents and waypoints that no longer fit are removed, and regions are cropped. *)

val layers : t -> TileGrid.t StringMap.t
(** Maps the name of each layer to its scenery *)

val layer : t -> string -> TileGrid.t
(** [layer bp name] is the scenery of the layer named [name].

    Precondition: [bp] has a layer named [name] *)

val contains_pos : t -> Position.t -> bool
(** Is the given position inside one of the blueprint's layers? *)

(** {1 Things on the layers}

    Adding something replaces anything of the same sort with the same name. *)

val agents : t -> agent StringMap.t
(** Maps the name of each agent to the agent *)

val add_agent : t -> agent -> unit
(** Adds an agent, replacing any agent already at its position *)

val remove_agent : t -> string -> unit
(** Removes the agent with the given name, if there is one *)

val agent_at : t -> Position.t -> agent option
(** The agent at the given position *)

val ambient_agents : t -> ambient_agent StringMap.t
(** Maps the name of each ambient agent to the ambient agent *)

val add_ambient_agent : t -> ambient_agent -> unit
val remove_ambient_agent : t -> string -> unit

val waypoints : t -> waypoint StringMap.t
(** Maps the name of each waypoint to the waypoint *)

val add_waypoint : t -> waypoint -> unit
(** Adds a waypoint, replacing any waypoint already at its position *)

val remove_waypoint : t -> string -> unit

val waypoint_at : t -> Position.t -> waypoint option
(** The waypoint at the given position *)

val regions : t -> Region.t StringMap.t
(** Maps the name of each region to the region *)

val add_region : t -> string -> Region.t -> unit
(** [add_region bp name region] adds the part of [region] which is inside of a layer *)

val remove_region : t -> string -> unit

val paths : t -> Path.t StringMap.t
(** Maps the name of each path to the path *)

val add_path : t -> string -> Path.t -> unit
val remove_path : t -> string -> unit

(* LAW:
   No two agents share a position, and neither do two waypoints
*)

(* LAW:
   Every region component is inside the boundaries of an existing layer, and so is
   every agent and waypoint, provided that it was when it was added
*)
