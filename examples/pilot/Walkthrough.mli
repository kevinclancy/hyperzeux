(** Knows how to win the lantern game. The pilots passed to these functions should come from [start]. *)

open Hyperzeux

val blueprint : Blueprint.t
(** The initial layout of the lantern game's board *)

val start : int -> Pilot.t
(** [start seed] starts the lantern game. The same seed always leads to the same game. The introduction begins after a
    second, so most tests call [Pilot.read_speech] next. *)

(** {1 Finding places}

    These describe the initial layout of the board, and don't depend on what has happened in a game. *)

val waypoint : string -> Cell.t
(** [waypoint name] is the location of the waypoint named [name].

    Raises [Not_found] if there's no such waypoint *)

val corner : string -> Cell.t
(** [corner region] is the top-left corner of the region named [region]. If the region is a single cell, such as
    ["grove plate"], that's the cell itself.

    Raises [Not_found] if there's no such region *)

(** {1 Playing} *)

val catch : Pilot.t -> string -> unit
(** [catch pilot firefly] chases the firefly named [firefly], and bumps into it so that it starts to follow the player.
    Does nothing unless the firefly is wandering.

    Raises [Failure] if the firefly still hasn't been caught after 500 tries *)

val visit_shrine : Pilot.t -> unit
(** Walks up to the shrine, which invites any fireflies that are following the player to settle down on it. The shrine only
    notices people who arrive, so if the player is already there, this leaves first and then comes back. *)

val open_grove : Pilot.t -> unit
(** Opens the gate to the grove by pushing the boulder onto the plate.

    Precondition: the boulder is where it started *)

val deliver : Pilot.t -> string -> unit
(** [deliver pilot firefly] catches the firefly named [firefly] and brings it to the shrine. Starts over if the goblin
    frightens it along the way. Returns once the firefly is glowing on its perch.

    Precondition: the player can reach the firefly. For ["Glimmer"], that means calling [open_grove] first. *)

val win : Pilot.t -> unit
(** Plays the whole game: reads the introduction, and then delivers every firefly, opening the grove along the way. Returns
    after the last firefly has settled down, by which time the closing scene has begun.

    Precondition: the game has just started *)
